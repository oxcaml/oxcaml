(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

module G = Lcnf_globals
module E = Lcnf_env
module B = Lcnf_build
module Int = Numbers.Int
module RE = Flambda2_simplify.Rebuilt_expr

type arm =
  { cidx : int;
    tag : int;
    is_block : bool;
    cont : Continuation.t;
    args : Simple.t list
  }

let arm (ctor : Lcnf_ctor.t) cont args =
  { cidx = Lcnf_ctor.cidx ctor;
    tag = Lcnf_ctor.tag ctor;
    is_block = Lcnf_ctor.is_block ctor;
    cont;
    args
  }

let arms_with_default ~(all_ctors : Lcnf_ctor.t list) ~explicit_arms
    ~default_cont =
  let is_explicit (ctor : Lcnf_ctor.t) =
    List.exists
      (fun arm -> Int.equal arm.cidx (Lcnf_ctor.cidx ctor))
      explicit_arms
  in
  match default_cont, all_ctors with
  | None, _ -> Some explicit_arms
  | Some _, [] -> None
  | Some cont, _ :: _ ->
    let default_arms =
      List.filter_map
        (fun ctor -> if is_explicit ctor then None else Some (arm ctor cont []))
        all_ctors
    in
    Some (explicit_arms @ default_arms)

(* A case of a switch: a value of the scrutinee, and the continuation to jump to
   with its arguments. *)
type case = int * Continuation.t * Simple.t list

(* Switches on [scrutinee]. A single case is taken without a test. *)
let switch acc t env ~scrutinee (cases : case list) =
  match cases with
  | [] -> Lcnf_calls.unsupported acc t env "match with no alternatives"
  | [(_, cont, args)] -> B.apply_cont env cont args
  | _ :: _ :: _ ->
    let arms =
      List.fold_left
        (fun arms (discriminant, cont, args) ->
          Target_ocaml_int.Map.add
            (G.target_int t discriminant)
            (Switch_arm.from_apply_cont
               (Flambda.Apply_cont.create cont ~args ~dbg:(E.dbg env)))
            arms)
        Target_ocaml_int.Map.empty cases
    in
    RE.create_switch B.are_rebuilding ~is_cold:false
      (Flambda.Switch.create ~condition_dbg:(E.dbg env) ~scrutinee ~arms)

(* Switches on the result of [prim], unless there is only one case. *)
let switch_on_prim acc t env name prim (cases : case list) =
  match cases with
  | [(_, cont, args)] -> B.apply_cont env cont args
  | [] | _ :: _ :: _ ->
    B.bind_prim t env name prim ~body:(fun scrutinee ->
        switch acc t env ~scrutinee cases)

let cases_by_cidx arms = List.map (fun arm -> arm.cidx, arm.cont, arm.args) arms

let cases_by_tag arms = List.map (fun arm -> arm.tag, arm.cont, arm.args) arms

let dispatch acc t env ~scrutinee ~(ty : Lcnf.ty) arms =
  if Lcnf.ty_is_scalar ty
  then switch acc t env ~scrutinee (cases_by_cidx arms)
  else
    let on_immediate arms =
      switch_on_prim acc t env "ctor_index"
        (Unary (Untag_immediate, scrutinee))
        (cases_by_tag arms)
    in
    let on_block arms =
      switch_on_prim acc t env "tag"
        (Unary (Get_tag, scrutinee))
        (cases_by_tag arms)
    in
    match List.partition (fun arm -> arm.is_block) arms with
    | [], immediates -> on_immediate immediates
    | blocks, [] -> on_block blocks
    | (_ :: _ as blocks), (_ :: _ as immediates) ->
      let immediate_cont = Continuation.create ~name:"is_immediate" () in
      let block_cont = Continuation.create ~name:"is_block" () in
      B.let_cont immediate_cont [] ~handler:(on_immediate immediates)
        ~body:
          (B.let_cont block_cont [] ~handler:(on_block blocks)
             ~body:
               (switch_on_prim acc t env "is_int"
                  (Unary (Is_int { variant_only = true }, scrutinee))
                  [0, block_cont, []; 1, immediate_cont, []]))

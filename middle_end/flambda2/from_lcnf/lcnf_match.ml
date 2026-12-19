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

module L = Lcnf
module G = Lcnf_globals
module B = Lcnf_build
module Int = Numbers.Int
module RE = Flambda2_simplify.Rebuilt_expr

type shape =
  | Immediate
  | Block

type arm =
  { cidx : int;
    tag : int;
    shape : shape;
    cont : Continuation.t;
    args : Simple.t list
  }

let arm (ctor : Lcnf_ctor.t) cont args =
  let shape =
    if Lcnf_ctor.is_block (Lcnf_ctor.layout ctor) then Block else Immediate
  in
  { cidx = (Lcnf_ctor.layout ctor).cidx;
    tag = Lcnf_ctor.tag ctor;
    shape;
    cont;
    args
  }

let arms_of_shape arms (shape : shape) =
  List.filter
    (fun arm ->
      match shape, arm.shape with
      | Immediate, Immediate | Block, Block -> true
      | Immediate, Block | Block, Immediate -> false)
    arms

let arms_with_default ~(all_ctors : Lcnf_ctor.t list) ~explicit_arms
    ~default_cont =
  let is_explicit (ctor : Lcnf_ctor.t) =
    List.exists
      (fun arm -> Int.equal arm.cidx (Lcnf_ctor.layout ctor).cidx)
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

(** Switches on [scrutinee], which holds the [discriminant] of an arm. *)
let switch acc t env ~scrutinee ~(discriminant : arm -> int) arms =
  match arms with
  | [] -> Lcnf_calls.unsupported acc t env "match with no alternatives"
  | [arm] -> B.apply_cont arm.cont arm.args
  | _ :: _ :: _ ->
    let arms =
      List.fold_left
        (fun arms arm ->
          Target_ocaml_int.Map.add
            (G.target_int t (discriminant arm))
            (Switch_arm.from_apply_cont
               (Flambda.Apply_cont.create arm.cont ~args:arm.args
                  ~dbg:Debuginfo.none))
            arms)
        Target_ocaml_int.Map.empty arms
    in
    RE.create_switch B.are_rebuilding ~is_cold:false
      (Flambda.Switch.create ~condition_dbg:Debuginfo.none ~scrutinee ~arms)

(** Switches on the result of [prim], unless there is only one arm. *)
let switch_on_prim acc t env name prim arms =
  match arms with
  | [arm] -> B.apply_cont arm.cont arm.args
  | [] | _ :: _ :: _ ->
    B.bind_prim t env name prim ~body:(fun scrutinee ->
        switch acc t env ~scrutinee ~discriminant:(fun arm -> arm.tag) arms)

let dispatch acc t env ~scrutinee ~(ty : L.ty) arms =
  if L.ty_is_scalar ty
  then switch acc t env ~scrutinee ~discriminant:(fun arm -> arm.cidx) arms
  else
    let on_immediate =
      switch_on_prim acc t env "ctor_index" (Unary (Untag_immediate, scrutinee))
    in
    let on_block =
      switch_on_prim acc t env "tag" (Unary (Get_tag, scrutinee))
    in
    match arms_of_shape arms Immediate, arms_of_shape arms Block with
    | immediates, [] -> on_immediate immediates
    | [], blocks -> on_block blocks
    | (_ :: _ as immediates), (_ :: _ as blocks) ->
      let immediate_cont = Continuation.create ~name:"is_immediate" () in
      let block_cont = Continuation.create ~name:"is_block" () in
      let is_int_arms =
        [ { cidx = 0; tag = 0; shape = Immediate; cont = block_cont; args = [] };
          { cidx = 1;
            tag = 1;
            shape = Immediate;
            cont = immediate_cont;
            args = []
          } ]
      in
      B.let_cont immediate_cont [] ~handler:(on_immediate immediates)
        ~body:
          (B.let_cont block_cont [] ~handler:(on_block blocks)
             ~body:
               (switch_on_prim acc t env "is_int"
                  (Unary (Is_int { variant_only = true }, scrutinee))
                  is_int_arms))

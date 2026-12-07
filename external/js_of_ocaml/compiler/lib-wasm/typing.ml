(* Wasm_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

open! Stdlib
open Code
open Global_flow

let debug = Debug.find "typing"

let times = Debug.find "times"

let can_unbox_parameters fun_info f =
  (* We can unbox the parameters of a function when all its call sites
     are known, and only this function is called there. It would be
     more robust to deal with more cases by using an intermediate
     function that unbox the parameters. When several functions can be
     call from the same call site, one could enforce somehow that they
     have the same signature. *)
  Call_graph_analysis.direct_calls_only fun_info f
  (* Direct calls to a [Code] target a specialized Wasm function with unboxed
     parameters, while closure and cross-unit calls go through a boxing
     wrapper (see [Generate.code_direct_function]). *)
  || Call_graph_analysis.direct_calls_to_code fun_info f

let can_unbox_return_value fun_info f =
  (* Unboxing return values can unoptimize a tail call. Since we are
     never unboxing then reboxing a value, this can only happen once
     in a sequence of tail calls, so this is not an issue. *)
  Call_graph_analysis.direct_calls_only fun_info f
  || Call_graph_analysis.direct_calls_to_code fun_info f

module Integer = struct
  type kind =
    | Ref
    | Large_normalized
    | Large_unnormalized
    | Small_normalized
    | Small_unnormalized

  let max_i31s = lazy (Targetint.to_int64 (Lazy.force Targetint.max_i31s))
  let min_i31s = lazy (Targetint.to_int64 (Lazy.force Targetint.min_i31s))

  let join r r' =
    match r, r' with
    | Ref, Ref -> Ref
    | Ref, (Small_normalized | Small_unnormalized) | (Small_normalized | Small_unnormalized), Ref
      when Config.Flag.portable_int () -> Large_normalized
    | Large_unnormalized, _ | _, Large_unnormalized -> Large_unnormalized
    | Large_normalized, _ | _, Large_normalized -> Large_normalized
    | Small_unnormalized, _ | _, Small_unnormalized -> Small_unnormalized
    | Small_normalized, _| _, Small_normalized  -> Small_normalized

  let kind_of_targetint i =
    if Config.Flag.portable_int ()
    then (
      let n = Targetint.to_int64 i in
      if Int64.(n >= (Lazy.force min_i31s) && n <= (Lazy.force max_i31s))
      then Small_normalized
      else Large_normalized)
    else Small_normalized

end

type boxed_number =
  | Int32
  | Int64
  | Nativeint
  | Float
  | Float32

type boxed_status =
  | Boxed
  | Unboxed

module Bigarray = struct
  let make ~kind ~layout : Optimization_hint.Bigarray.t =
    { unsafe = false
    ; kind =
        (match kind with
        | 0 -> Float32
        | 1 -> Float64
        | 2 -> Int8_signed
        | 3 -> Int8_unsigned
        | 4 -> Int16_signed
        | 5 -> Int16_unsigned
        | 6 -> Int32
        | 7 -> Int64
        | 8 -> Int
        | 9 -> Nativeint
        | 10 -> Complex32
        | 11 -> Complex64
        | 12 -> Int8_unsigned
        | 13 -> Float16
        | _ -> assert false)
    ; layout =
        (match layout with
        | 0 -> C
        | 1 -> Fortran
        | _ -> assert false)
    }

  let print f { Optimization_hint.Bigarray.kind; layout; _ } =
    Format.fprintf
      f
      "bigarray{%s,%s}"
      (match kind with
      | Float32 -> "float32"
      | Float32_t -> "float32_t"
      | Float64 -> "float64"
      | Int8_signed -> "sint8"
      | Int8_unsigned -> "uint8"
      | Int16_signed -> "sint16"
      | Int16_unsigned -> "uint16"
      | Int32 -> "int32"
      | Int64 -> "int64"
      | Int -> "int"
      | Nativeint -> "nativeint"
      | Complex32 -> "complex32"
      | Complex64 -> "complex64"
      | Float16 -> "float16")
      (match layout with
      | C -> "C"
      | Fortran -> "Fortran")

  let equal
      { Optimization_hint.Bigarray.unsafe; kind; layout }
      { Optimization_hint.Bigarray.unsafe = unsafe'; kind = kind'; layout = layout' } =
    Bool.equal unsafe unsafe' && phys_equal kind kind' && phys_equal layout layout'
end

type typ =
  | Top
  | Int of Integer.kind
  | Number of boxed_number * boxed_status
  | Tuple of typ array
      (** This value is a block or an integer; if it's an integer, an
          overapproximation of the possible values of each of its
          fields is given by the array of types *)
  | Bigarray of Optimization_hint.Bigarray.t
  | Null
  | Bot

module Domain = struct
  type t = typ

  let rec join t t' =
    match t, t' with
    | Bot, t | t, Bot -> t
    | Int r, Int r' -> Int (Integer.join r r')
    | Number (n, b), Number (n', b') ->
        if Poly.equal n n'
        then
          Number
            ( n
            , match b, b' with
              | Unboxed, _ | _, Unboxed -> Unboxed
              | Boxed, Boxed -> Boxed )
        else Top
    | Tuple t, Tuple t' ->
        let l = Array.length t in
        let l' = Array.length t' in
        Tuple
          (if l = l'
           then Array.map2 ~f:join t t'
           else
             Array.init (max l l') ~f:(fun i ->
                 if i < l then if i < l' then join t.(i) t'.(i) else t.(i) else t'.(i)))
    | (Int _ | Null), Tuple _ -> t'
    | Tuple _, (Int _ | Null) -> t
    | Bigarray b, Bigarray b' when Bigarray.equal b b' -> t
    | Null, Null -> Null
    | Top, _ | _, Top -> Top
    | (Int _ | Number _ | Tuple _ | Bigarray _ | Null), _ -> Top

  let join_set ?(others = false) f s =
    if others then Top else Var.Set.fold (fun x a -> join (f x) a) s Bot

  let rec equal t t' =
    match t, t' with
    | Top, Top | Bot, Bot -> true
    | Int t, Int t' -> Poly.equal t t'
    | Number (t, b), Number (t', b') -> Poly.equal t t' && Poly.equal b b'
    | Tuple t, Tuple t' ->
        Array.length t = Array.length t' && Array.for_all2 ~f:equal t t'
    | Bigarray b, Bigarray b' -> Bigarray.equal b b'
    | Null, Null -> true
    | (Top | Tuple _ | Int _ | Number _ | Bigarray _ | Null | Bot), _ -> false

  let bot = Bot

  let depth_threshold = 4

  let rec depth t =
    match t with
    | Top | Bot | Number _ | Int _ | Bigarray _ | Null -> 0
    | Tuple l -> 1 + Array.fold_left ~f:(fun acc t' -> max (depth t') acc) l ~init:0

  let rec truncate depth t =
    match t with
    | Top | Bot | Number _ | Int _ | Bigarray _ | Null -> t
    | Tuple l ->
        if depth = 0
        then Top
        else Tuple (Array.map ~f:(fun t' -> truncate (depth - 1) t') l)

  let limit t = if depth t > depth_threshold then truncate depth_threshold t else t

  let box t =
    match t with
    | Int _ -> Int Ref
    | Number (n, _) -> Number (n, Boxed)
    | _ -> t

  let rec print f t =
    match t with
    | Top -> Format.fprintf f "top"
    | Bot -> Format.fprintf f "bot"
    | Int k ->
        Format.fprintf
          f
          "int{%s}"
          (match k with
          | Ref -> "ref"
          | Large_normalized -> "large_normalized"
          | Large_unnormalized -> "large_unnormalized"
          | Small_normalized -> "small_normalized"
          | Small_unnormalized -> "small_unnormalized")
    | Number (n, b) ->
        Format.fprintf
          f
          "%s{%s}"
          (match n with
          | Int32 -> "int32"
          | Int64 -> "int64"
          | Nativeint -> "nativeint"
          | Float -> "float"
          | Float32 -> "float32")
          (match b with
          | Boxed -> "boxed"
          | Unboxed -> "unboxed")
    | Bigarray b -> Bigarray.print f b
    | Null -> Format.fprintf f "null"
    | Tuple t ->
        Format.fprintf
          f
          "(%a)"
          (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f ",") print)
          (Array.to_list t)
end

let update_deps st { blocks; _ } =
  let add_dep st x y = Var.Tbl.set st.deps y (x :: Var.Tbl.get st.deps y) in
  Addr.Map.iter
    (fun _ block ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, Block (_, lst, _, _)) -> Array.iter ~f:(fun y -> add_dep st x y) lst
          | Let
              ( x
              , Prim
                  ( Extern
                      ( ( "%int_and"
                        | "%int_or"
                        | "%int_xor"
                        | "caml_ba_get_1"
                        | "caml_ba_get_2"
                        | "caml_ba_get_3"
                        | "caml_ba_get_generic"
                        | "caml_ba_get_raw_unsafe" )
                      , _ )
                  , lst ) ) ->
              (* The return type of these primitives depend on the input type *)
              List.iter
                ~f:(fun p ->
                  match p with
                  | Pc _ -> ()
                  | Pv y -> add_dep st x y)
                lst
          | Let (x, Apply_code { code; _ }) -> (
              match Var.Map.find_opt code st.return_values with
              | Some s -> Var.Set.iter (fun y -> add_dep st x y) s
              | None -> ())
          | _ -> ()))
    blocks

(* The parameters of functions that can be called from unknown call
   sites are boxed. So are the variables bound to the values returned
   by a call to a function returning several values, unless the
   function is known and only called directly. *)
let mark_boxed_function_parameters ~fun_info ~global_flow_info { blocks; _ } =
  let boxed_function_parameters = Var.ISet.empty () in
  let set x = Var.ISet.add boxed_function_parameters x in
  Addr.Map.iter
    (fun _ block ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, (Closure (params, _, _) | Code { params; _ }))
            when not (can_unbox_parameters fun_info x) -> List.iter ~f:set params
          | Let_multi (l, Multi_apply { f; _ }) -> (
              match Global_flow.get_unique_closure global_flow_info f with
              | Some (g, _) when can_unbox_return_value fun_info g -> ()
              | Some _ | None -> List.iter ~f:set l)
          | Let_multi (l, Multi_apply_code { code; _ }) ->
              (* This only holds for code that is defined in the program. *)
              if not (can_unbox_return_value fun_info code) then List.iter ~f:set l
          | _ -> ()))
    blocks;
  boxed_function_parameters

let repr_to_type (r : Optimization_hint.repr) : typ =
  match r with
  | Value -> Top
  | Float -> Number (Float, Boxed)
  | Int32 -> Number (Int32, Boxed)
  | Nativeint -> Number (Nativeint, Boxed)
  | Int64 -> Number (Int64, Boxed)
  | Int -> Int Ref

let rec iter_params_and_args ~f params args =
  match params, args with
  | p :: params, a :: args ->
      f p a;
      iter_params_and_args ~f params args
  | _ -> ()

let block_parameter_sources { blocks; _ } =
  let sources = Var.Hashtbl.create 16 in
  let cont (pc, args) =
    match Addr.Map.find_opt pc blocks with
    | Some block -> iter_params_and_args ~f:(Var.Hashtbl.add sources) block.params args
    | None -> ()
  in
  let instr_conts i =
    match i with
    | Let (_, (Closure (_, c, _) | Code { cont = c; _ })) -> cont c
    | _ -> ()
  in
  let branch_conts (branch : Code.last) =
    match branch with
    | Branch c | Poptrap c -> cont c
    | Cond (_, c, c') | Pushtrap (c, _, c') ->
        cont c;
        cont c'
    | Switch (_, a) -> Array.iter ~f:cont a
    | Return _ | Return_multi _ | Raise _ | Stop -> ()
  in
  Addr.Map.iter
    (fun _ block ->
      List.iter ~f:instr_conts block.body;
      branch_conts block.branch)
    blocks;
  sources

(* The variables used as integers: operands of integer operations and
   comparisons, conditions, and variables passed to a block parameter that
   is used as an integer. *)
let integer_uses ({ blocks; _ } as p) =
  let uses = Var.ISet.empty () in
  let sources = block_parameter_sources p in
  let rec use x =
    if not (Var.ISet.mem uses x)
    then (
      Var.ISet.add uses x;
      List.iter ~f:use (Var.Hashtbl.find_all sources x))
  in
  let use_arg a =
    match a with
    | Pv x -> use x
    | Pc _ -> ()
  in
  let instr_uses i =
    match i with
    | Let (_, Prim (Extern (name, _), args))
      when String.starts_with ~prefix:"%int_" name
           || String.starts_with ~prefix:"%direct_int_" name -> List.iter ~f:use_arg args
    | Let (_, Prim ((Lt | Le | Ult), args)) -> List.iter ~f:use_arg args
    | _ -> ()
  in
  let branch_uses (branch : Code.last) =
    match branch with
    | Cond (x, _, _) | Switch (x, _) -> use x
    | Return _ | Return_multi _ | Raise _ | Stop | Branch _ | Pushtrap _ | Poptrap _ -> ()
  in
  Addr.Map.iter
    (fun _ block ->
      List.iter ~f:instr_uses block.body;
      branch_uses block.branch)
    blocks;
  uses

(* Only unbox an [Int] parameter when the function uses it as an integer,
   because re-boxing a large integer is not free. Other numeric parameters
   are unboxed unconditionally and reverted by [box_numbers] if used boxed. *)
let unboxed_parameter_type ~integer_uses p (r : Optimization_hint.repr) =
  match r with
  | Value -> Top
  | Float -> Number (Float, Unboxed)
  | Int32 -> Number (Int32, Unboxed)
  | Nativeint -> Number (Nativeint, Unboxed)
  | Int64 -> Number (Int64, Unboxed)
  | Int ->
      if Var.ISet.mem (Lazy.force integer_uses) p
      then
        Int (if Config.Flag.portable_int () then Large_normalized else Small_normalized)
      else Int Ref

let rec add_code_parameter_type_hints h ~integer_uses ~unbox params param_reprs =
  (* Skip the last parameter, which is the closure and has no type hint. *)
  match params, param_reprs with
  | p :: (_ :: _ as params), r :: param_reprs ->
      (match
         if unbox then unboxed_parameter_type ~integer_uses p r else repr_to_type r
       with
      | Top -> ()
      | t -> Var.Hashtbl.replace h p t);
      add_code_parameter_type_hints h ~integer_uses ~unbox params param_reprs
  | _ -> ()

let collect_parameter_type_hints ~fun_info ({ blocks; _ } as p) =
  let h = Var.Hashtbl.create 16 in
  let integer_uses = lazy (integer_uses p) in
  Addr.Map.iter
    (fun _ block ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (_, Closure (params, _, (Some { params = param_reprs; _ }, _, _))) ->
              List.iter2
                ~f:(fun p r ->
                  match repr_to_type r with
                  | Top -> ()
                  | t -> Var.Hashtbl.replace h p t)
                params
                param_reprs
          | Let (c, Code { params; hint = Some { params = param_reprs; _ }; _ }) ->
              add_code_parameter_type_hints
                h
                ~integer_uses
                ~unbox:(can_unbox_parameters fun_info c)
                params
                param_reprs
          | _ -> ()))
    blocks;
  h

let collect_code_arguments ~global_flow_state ~fun_info { blocks; _ } =
  let h = Var.Hashtbl.create 16 in
  let add p a =
    Var.Hashtbl.replace h p (a :: Option.value ~default:[] (Var.Hashtbl.find_opt h p))
  in
  let collect i =
    match i with
    | ( Let (_, Apply_code { code; args; _ })
      | Let_multi (_, Multi_apply_code { code; args; _ }) )
      when can_unbox_parameters fun_info code -> (
        match global_flow_state.Global_flow.defs.(Var.idx code) with
        | Expr (Code { params; _ }) -> iter_params_and_args ~f:add params args
        | _ -> ())
    | _ -> ()
  in
  Addr.Map.iter (fun _ block -> List.iter ~f:collect block.body) blocks;
  h

type st =
  { global_flow_state : Global_flow.state
  ; global_flow_info : Global_flow.info
  ; boxed_function_parameters : Var.ISet.t
  ; parameter_type_hints : typ Var.Hashtbl.t
  ; fun_info : Call_graph_analysis.t
  ; code_arguments : Var.t list Var.Hashtbl.t
        (** Maps each unboxable [Code] parameter to the arguments passed to it
            by [Apply_code] calls. *)
  }

let rec constant_type (c : constant) =
  match c with
  | Int i -> Int (Integer.kind_of_targetint i)
  | Int32 _ -> Number (Int32, Unboxed)
  | Int64 _ -> Number (Int64, Unboxed)
  | NativeInt _ -> Number (Nativeint, Unboxed)
  | Float _ -> Number (Float, Unboxed)
  | Float32 _ -> Number (Float32, Unboxed)
  | Tuple (_, a, _) -> Tuple (Array.map ~f:(fun c' -> Domain.box (constant_type c')) a)
  | Null_ -> Null
  | _ -> Top

let arg_type ~approx arg =
  match arg with
  | Pc c -> constant_type c
  | Pv x -> Var.Tbl.get approx x

let bigarray_element_type (kind : Optimization_hint.Bigarray.kind) =
  match kind with
  | Float16 | Float32 | Float64 -> Number (Float, Unboxed)
  | Float32_t -> Number (Float32, Unboxed)
  | Int8_signed | Int8_unsigned | Int16_signed | Int16_unsigned -> Int Small_normalized
  | Int ->
    if Config.Flag.portable_int ()
    then Int Large_unnormalized
    else Int Small_unnormalized
  | Int32 -> Number (Int32, Unboxed)
  | Int64 -> Number (Int64, Unboxed)
  | Nativeint -> Number (Nativeint, Unboxed)
  | Complex32 | Complex64 -> Tuple [| Number (Float, Boxed); Number (Float, Boxed) |]

let bigarray_type ~approx ba =
  match arg_type ~approx ba with
  | Bot -> Bot
  | Bigarray { kind; _ } -> bigarray_element_type kind
  | _ -> Top

let primitive_types = String.Hashtbl.create 16

let prim_type ~st ~approx prim hint args =
  match prim with
  | "%int_and" when Config.Flag.portable_int () -> Int Large_unnormalized
  | "%int_and" -> (
      match List.map ~f:(fun x -> arg_type ~approx x) args with
      | [ (Bot | Int (Ref | Small_normalized)); _ ] | [ _; (Bot | Int (Ref | Small_normalized)) ] ->
          Int Small_normalized
      | _ -> Int Small_unnormalized)
  | "%int_or" | "%int_xor" when Config.Flag.portable_int () -> Int Large_unnormalized
  | "%int_or" | "%int_xor" -> (
      match List.map ~f:(fun x -> arg_type ~approx x) args with
      | [ (Bot | Int (Ref | Small_normalized)); (Bot | Int (Ref | Small_normalized)) ] ->
          Int Small_normalized
      | _ -> Int Small_unnormalized)
  | "caml_ba_create" -> (
      match args with
      | [ Pc (Int kind); Pc (Int layout); _ ] ->
          Bigarray
            (Bigarray.make
               ~kind:(Targetint.to_int_exn kind)
               ~layout:(Targetint.to_int_exn layout))
      | _ -> Top)
  | "caml_ba_get_1" | "caml_ba_get_2" | "caml_ba_get_3" | "caml_ba_get_raw_unsafe" -> (
      match hint, args with
      | Some (Optimization_hint.Hint_bigarray { kind; _ }), _ ->
          bigarray_element_type kind
      | _, ba :: _ -> bigarray_type ~approx ba
      | _, [] -> Top)
  | "caml_ba_get_generic" -> (
      match args with
      | ba :: Pv indices :: _ -> (
          match st.global_flow_state.defs.(Var.idx indices) with
          | Expr (Block _) -> bigarray_type ~approx ba
          | _ -> Top)
      | [] | [ _ ] | _ :: Pc _ :: _ -> Top)
  | _ -> (
      match String.Hashtbl.find_opt primitive_types prim with
      | Some (_, typ) -> typ
      | None -> Top)

let reset () = String.Hashtbl.reset primitive_types

let register_prim nm ~unbox typ = String.Hashtbl.replace primitive_types nm (unbox, typ)

let apply_code_type st approx code : Domain.t =
  match st.global_flow_state.defs.(Var.idx code) with
  | Expr (Code _) -> (
      (* Infer the result from the code's return values rather than its
         return hint; refining [Top] only at the call site can assign
         mismatched representations around a tail-call cycle and force
         boxing on every call. *)
      match Var.Map.find_opt code st.global_flow_state.return_values with
      | Some s ->
          let res = Domain.join_set (fun y -> Var.Tbl.get approx y) s in
          if can_unbox_return_value st.fun_info code then res else Domain.box res
      | None -> Top)
  | Expr _ | Phi _ -> Top

let untracked_array_element_type approx y : Domain.t =
  match Var.Tbl.get approx y with
  | Tuple t ->
      Domain.box (Array.fold_left ~f:(fun acc t -> Domain.join t acc) ~init:Domain.bot t)
  | Bot -> Bot
  | _ -> Top

let propagate st approx x : Domain.t =
  match st.global_flow_state.defs.(Var.idx x) with
  | Phi { known; others; unit } -> (
      let res = Domain.join_set ~others (fun y -> Var.Tbl.get approx y) known in
      let res = if unit then Domain.join (Int Small_normalized) res else res in
      let res =
        if Var.ISet.mem st.boxed_function_parameters x then Domain.box res else res
      in
      match res with
      | Top -> (
          match Var.Hashtbl.find_opt st.parameter_type_hints x with
          | Some t -> t
          | None -> Top)
      | _ -> res)
  | Expr e -> (
      match e with
      | Constant c -> constant_type c
      | Closure _ -> Top
      | Code _
      | External_code _
      | Set_of_closures _
      | Project_function_slot _
      | Project_value_slot _ -> Top
      | Apply_code { code; _ } -> apply_code_type st approx code
      | Block (_, lst, _, _) ->
          Tuple
            (Array.mapi
               ~f:(fun i y ->
                 match st.global_flow_state.mutable_fields.(Var.idx x) with
                 | All_fields -> Top
                 | Some_fields s when IntSet.mem i s -> Top
                 | Some_fields _ | No_field ->
                     Domain.limit (Domain.box (Var.Tbl.get approx y)))
               lst)
      | Field (_, _, Float) -> Number (Float, Unboxed)
      | Field (y, n, Non_float) -> (
          match Var.Tbl.get approx y with
          | Tuple t -> if n < Array.length t then t.(n) else Bot
          | Top -> Top
          | _ -> Bot)
      | Prim
          ( Extern
              (("caml_check_bound" | "caml_check_bound_float" | "caml_check_bound_gen"), _)
          , [ Pv y; _ ] ) -> Var.Tbl.get approx y
      | Prim ((Array_get | Extern ("caml_array_unsafe_get", _)), [ Pv y; _ ]) -> (
          match Var.Tbl.get st.global_flow_info.info_approximation y with
          | Values { known; others = false }
            when Var.Set.is_empty known && Call_graph_analysis.has_code st.fun_info ->
              (* A constant array (such as a Flambda switch table) is not
                 tracked by [Global_flow], so [known] is empty and the next
                 case would infer [Bot], leading to wrong unboxing when a
                 [Code] returns the element. Restricted to programs with
                 [Code] to keep other programs unchanged. *)
              untracked_array_element_type approx y
          | Values { known; others } ->
              Domain.join_set
                ~others
                (fun z ->
                  match st.global_flow_state.defs.(Var.idx z) with
                  | Expr (Block (_, lst, _, _)) ->
                      let m =
                        match st.global_flow_state.mutable_fields.(Var.idx z) with
                        | No_field -> false
                        | Some_fields _ | All_fields -> true
                      in
                      if m
                      then Top
                      else
                        Domain.box
                          (Array.fold_left
                             ~f:(fun acc t -> Domain.join (Var.Tbl.get approx t) acc)
                             ~init:Domain.bot
                             lst)
                  | Expr (Closure _) -> Bot
                  | Phi _ | Expr _ -> assert false)
                known
          | Top -> Top)
      | Prim (Array_get, _) -> Top
      | Prim ((Vectlength _ | Not | IsInt _ | Eq | Neq | Lt | Le | Ult), _) ->
          Int Small_normalized
      | Prim (Extern (prim, hint), args) -> prim_type ~st ~approx prim hint args
      | Special _ -> Top
      | Apply { f; args; _ } -> (
          match Var.Tbl.get st.global_flow_info.info_approximation f with
          | Values { known; others } ->
              Domain.join_set
                ~others
                (fun g ->
                  match st.global_flow_state.defs.(Var.idx g) with
                  | Expr (Closure (params, _, _))
                    when List.length args = List.length params ->
                      let res =
                        Domain.join_set
                          (fun y ->
                            match st.global_flow_state.defs.(Var.idx y) with
                            | Expr
                                (Prim
                                   ( Extern ("caml_ba_create", _)
                                   , [ Pv kind; Pv layout; _ ] )) -> (
                                let m =
                                  List.fold_left2
                                    ~f:(fun m p a -> Var.Map.add p a m)
                                    ~init:Var.Map.empty
                                    params
                                    args
                                in
                                try
                                  match
                                    ( st.global_flow_state.defs.(Var.idx
                                                                   (Var.Map.find kind m))
                                    , st.global_flow_state.defs.(Var.idx
                                                                   (Var.Map.find layout m))
                                    )
                                  with
                                  | ( Expr (Constant (Int kind))
                                    , Expr (Constant (Int layout)) ) ->
                                      Bigarray
                                        (Bigarray.make
                                           ~kind:(Targetint.to_int_exn kind)
                                           ~layout:(Targetint.to_int_exn layout))
                                  | _ -> raise Not_found
                                with Not_found -> Var.Tbl.get approx y)
                            | _ -> Var.Tbl.get approx y)
                          (Var.Map.find g st.global_flow_state.return_values)
                      in
                      if can_unbox_return_value st.fun_info g then res else Domain.box res
                  | Expr (Closure (_, _, _)) ->
                      (* The function is partially applied or over applied *)
                      Top
                  | Expr (Block _) -> Bot
                  | Phi _ | Expr _ -> assert false)
                known
          | Top -> Top))

module G = Dgraph.Make_Imperative (Var) (Var.ISet) (Var.Tbl)
module Solver = G.Solver (Domain)

let solver st =
  let associated_list h x = Var.Hashtbl.find_opt h x |> Option.value ~default:[] in
  let g =
    { G.domain = st.global_flow_state.vars
    ; G.iter_children =
        (fun f x ->
          List.iter ~f (Var.Tbl.get st.global_flow_state.deps x);
          List.iter
            ~f:(fun g ->
              List.iter ~f (associated_list st.global_flow_state.function_call_sites g))
            (associated_list st.global_flow_state.functions_from_returned_value x))
    }
  in
  Solver.f () g (propagate st)

let type_specialized_primitive types global_flow_state name args =
  match name with
  | "caml_greaterthan"
  | "caml_greaterequal"
  | "caml_lessthan"
  | "caml_lessequal"
  | "caml_equal"
  | "caml_notequal"
  | "caml_compare" -> (
      match List.map ~f:(arg_type ~approx:types) args with
      | [ Int _; Int _ ]
      | [ Number (Int32, _); Number (Int32, _) ]
      | [ Number (Int64, _); Number (Int64, _) ]
      | [ Number (Nativeint, _); Number (Nativeint, _) ]
      | [ Number (Float, _); Number (Float, _) ]
      | [ Number (Float32, _); Number (Float32, _) ] -> true
      | _ -> false)
  | "caml_ba_get_1"
  | "caml_ba_get_2"
  | "caml_ba_get_3"
  | "caml_ba_set_1"
  | "caml_ba_set_2"
  | "caml_ba_set_3" -> (
      match args with
      | Pv x :: _ -> (
          match Var.Tbl.get types x with
          | Bigarray _ -> true
          | _ -> false)
      | _ -> false)
  | "caml_ba_get_generic" | "caml_ba_set_generic" -> (
      match args with
      | Pv x :: Pv indices :: _ -> (
          match Var.Tbl.get types x, global_flow_state.defs.(Var.idx indices) with
          | Bigarray _, Expr (Block _) -> true
          | _ -> false)
      | _ -> false)
  | _ -> false

let box_code_arguments st types ~box ~code ~args =
  match st.global_flow_state.defs.(Var.idx code) with
  | Expr (Code { params; _ }) when can_unbox_parameters st.fun_info code ->
      iter_params_and_args params args ~f:(fun p a ->
          match Var.Tbl.get types p with
          | Number (_, Unboxed) -> ()
          | _ -> box a)
  | _ -> List.iter ~f:box args

let box_numbers p st types =
  (* We box numbers eagerly if the boxed value is ever used. *)
  let should_box = Var.ISet.empty () in
  let rec box y =
    if not (Var.ISet.mem should_box y)
    then (
      Var.ISet.add should_box y;
      let typ = Var.Tbl.get types y in
      (match typ with
      | Number (n, Unboxed) -> Var.Tbl.set types y (Number (n, Boxed))
      | _ -> ());
      match typ with
      | Number (_, Unboxed) | Top -> (
          match st.global_flow_state.defs.(Var.idx y) with
          | Expr (Apply { f; _ }) -> (
              match Global_flow.get_unique_closure st.global_flow_info f with
              | None -> ()
              | Some (g, _) ->
                  if can_unbox_return_value st.fun_info g
                  then
                    let s = Var.Map.find g st.global_flow_info.info_return_vals in
                    Var.Set.iter box s)
          | Expr (Apply_code { code; _ }) -> (
              if can_unbox_return_value st.fun_info code
              then
                match Var.Map.find_opt code st.global_flow_info.info_return_vals with
                | Some s -> Var.Set.iter box s
                | None -> ())
          | Expr _ -> ()
          | Phi { known; _ } -> (
              Var.Set.iter box known;
              match Var.Hashtbl.find_opt st.code_arguments y with
              | Some args -> List.iter ~f:box args
              | None -> ()))
      | Number (_, Boxed) | Int _ | Tuple _ | Bigarray _ | Null | Bot -> ())
  in
  Code.fold_closures
    p
    (fun name_opt _ (pc, _) _ () ->
      traverse
        { fold = Code.fold_children }
        (fun pc () ->
          let b = Addr.Map.find pc p.blocks in
          List.iter
            ~f:(fun i ->
              match i with
              | Let (_, e) -> (
                  match e with
                  | Apply { f; args; _ } ->
                      if
                        match Global_flow.get_unique_closure st.global_flow_info f with
                        | None -> true
                        | Some (g, _) -> not (can_unbox_parameters st.fun_info g)
                      then List.iter ~f:box args
                  | Block (tag, lst, _, _) -> if tag <> 254 then Array.iter ~f:box lst
                  | Set_of_closures { function_slots = _; value_slots } ->
                      List.iter ~f:(fun (_, y) -> box y) value_slots
                  | Project_function_slot { closure; _ }
                  | Project_value_slot { closure; _ } -> box closure
                  | Apply_code { code; closure; args } ->
                      Option.iter ~f:box closure;
                      box_code_arguments st types ~box ~code ~args
                  | Code _ | External_code _ -> ()
                  | Prim (Extern (s, _), args) ->
                      if
                        not
                          (String.Hashtbl.mem primitive_types s
                           && fst (String.Hashtbl.find primitive_types s)
                          || type_specialized_primitive types st.global_flow_state s args
                          )
                      then
                        List.iter
                          ~f:(fun a ->
                            match a with
                            | Pv y -> box y
                            | Pc _ -> ())
                          args
                  | Prim ((Eq | Neq), args) ->
                      List.iter
                        ~f:(fun a ->
                          match a with
                          | Pv y -> box y
                          | Pc _ -> ())
                        args
                  | Prim ((Vectlength _ | Array_get | Not | IsInt _ | Lt | Le | Ult), _)
                  | Field _ | Closure _ | Constant _ | Special _ -> ())
              | Set_field (_, _, Non_float, y) | Array_set (_, _, y) -> box y
              | Let_multi (_, Multi_apply { f; args; _ }) ->
                  if
                    match Global_flow.get_unique_closure st.global_flow_info f with
                    | None -> true
                    | Some (g, _) -> not (can_unbox_parameters st.fun_info g)
                  then List.iter ~f:box args
              | Let_multi (_, Multi_apply_code { code; closure; args }) ->
                  Option.iter ~f:box closure;
                  box_code_arguments st types ~box ~code ~args
              | Assign _ | Offset_ref _ | Set_field (_, _, Float, _) | Event _ -> ())
            b.body;
          match b.branch with
          | Return y ->
              Option.iter
                ~f:(fun g -> if not (can_unbox_return_value st.fun_info g) then box y)
                name_opt
          | Return_multi l ->
              Option.iter
                ~f:(fun g ->
                  if not (can_unbox_return_value st.fun_info g) then List.iter ~f:box l)
                name_opt
          | Raise _ | Stop | Branch _ | Cond _ | Switch _ | Pushtrap _ | Poptrap _ -> ())
        pc
        p.blocks
        ())
    ()

let print_opt types global_flow_state f e =
  match e with
  | Prim (Extern (name, _), args)
    when type_specialized_primitive types global_flow_state name args ->
      Format.fprintf f " OPT"
  | _ -> ()

type t =
  { types : typ Var.Tbl.t
  ; return_types : typ Var.Hashtbl.t
  ; multi_return_types : typ list Var.Hashtbl.t
        (* For functions that return several values *)
  }

let f ~global_flow_state ~global_flow_info ~fun_info ~deadcode_sentinel p =
  let t = Timer.make () in
  update_deps global_flow_state p;
  let boxed_function_parameters =
    mark_boxed_function_parameters ~fun_info ~global_flow_info p
  in
  let parameter_type_hints = collect_parameter_type_hints ~fun_info p in
  let st =
    { global_flow_state
    ; global_flow_info
    ; boxed_function_parameters
    ; parameter_type_hints
    ; fun_info
    ; code_arguments = collect_code_arguments ~global_flow_state ~fun_info p
    }
  in
  let types = solver st in
  Var.Tbl.set types deadcode_sentinel (Int Small_normalized);
  box_numbers p st types;
  if times () then Format.eprintf "  type analysis: %a@." Timer.print t;
  if debug ()
  then (
    Var.ISet.iter
      (fun x ->
        match global_flow_state.defs.(Var.idx x) with
        | Expr _ -> ()
        | Phi _ ->
            let t = Var.Tbl.get types x in
            if not (Domain.equal t Top)
            then Format.eprintf "%a: %a@." Var.print x Domain.print t)
      global_flow_state.vars;
    Print.program
      Format.err_formatter
      (fun _ i ->
        match i with
        | Instr (Let (x, e)) ->
            Format.asprintf
              "{%a}%a"
              Domain.print
              (Var.Tbl.get types x)
              (print_opt types global_flow_state)
              e
        | _ -> "")
      p);
  let return_types = Var.Hashtbl.create 128 in
  Code.fold_closures
    p
    (fun name_opt _ _ _ () ->
      Option.iter
        ~f:(fun f ->
          if can_unbox_return_value fun_info f
          then
            let s = Var.Map.find f global_flow_info.info_return_vals in
            Var.Hashtbl.replace
              return_types
              f
              (Var.Set.fold (fun x t -> Domain.join (Var.Tbl.get types x) t) s Bot))
        name_opt)
    ();
  let multi_return_types = Var.Hashtbl.create 16 in
  let multi_return_values = Code.multi_return_values p in
  Addr.Map.iter
    (fun _ block ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (f, (Closure (_, _, (_, _, results)) | Code { results; _ }))
            when results > 1 && can_unbox_return_value fun_info f ->
              let l =
                Var.Map.find_opt f multi_return_values |> Option.value ~default:[]
              in
              Var.Hashtbl.replace
                multi_return_types
                f
                (List.init ~len:results ~f:(fun i ->
                     List.fold_left
                       ~f:(fun t l' -> Domain.join (Var.Tbl.get types (List.nth l' i)) t)
                       ~init:Bot
                       l))
          | _ -> ()))
    p.blocks;
  { types; return_types; multi_return_types }

let var_type info x = Var.Tbl.get info.types x

let return_type info f =
  Var.Hashtbl.find_opt info.return_types f |> Option.value ~default:Top

let multi_return_types info f ~results =
  match Var.Hashtbl.find_opt info.multi_return_types f with
  | Some l -> l
  | None -> List.init ~len:results ~f:(fun _ -> Top)

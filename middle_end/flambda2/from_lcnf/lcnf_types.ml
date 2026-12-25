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

module K = Flambda_kind
module KS = Flambda_kind.With_subkind

let kind_of_ty (ty : Lcnf.ty) : KS.t =
  match ty with
  | Object | Tobject | Tagged | Erased | Void -> KS.any_value
  | Uint8 | Uint16 | Uint32 -> KS.naked_immediate
  | Uint64 -> KS.naked_int64
  | Usize -> KS.naked_nativeint
  | Float -> KS.naked_float
  | Float32 -> KS.naked_float32

let result_arity ty = Flambda_arity.create_singletons [kind_of_ty ty]

let param_arity (params : Lcnf.binder list) : [`Complex] Flambda_arity.t =
  Flambda_arity.create
    (List.map
       (fun (param : Lcnf.binder) : _ Flambda_arity.Component_for_creation.t ->
         if Lcnf.ty_is_void param.ty
         then Unboxed_product []
         else Singleton (kind_of_ty param.ty))
       params)

let closed_term_param_arity : [`Complex] Flambda_arity.t =
  Flambda_arity.create [Unboxed_product []]

let is_passed_to_extern (ty : Lcnf.ty) =
  match ty with
  | Void | Erased -> false
  | Object | Tobject | Tagged | Uint8 | Uint16 | Uint32 | Uint64 | Usize | Float
  | Float32 ->
    true

let extern_params_and_args (params : Lcnf.binder list) args =
  List.combine params args
  |> List.filter (fun ((param : Lcnf.binder), _) ->
      is_passed_to_extern param.ty)
  |> List.split

let is_macos_arm64 () =
  match Target_system.architecture () with
  | AArch64 -> Target_system.is_macos ()
  | IA32 | X86_64 | ARM | POWER | Z | Riscv -> false

(* The C calling convention of arm64 passes the first eight integer arguments in
   registers and the others on the stack. Floating-point arguments use other
   registers. *)
let arm64_integer_argument_registers = 8

(* The kind with which an argument of a C function is passed on the stack on
   macOS for arm64. *)
let c_stack_kind (ty : Lcnf.ty) =
  match ty with
  | Uint8 -> KS.naked_int8
  | Uint16 -> KS.naked_int16
  | Uint32 -> KS.naked_int32
  | Object | Tobject | Tagged | Erased | Void | Uint64 | Usize | Float | Float32
    ->
    kind_of_ty ty

let c_param_arity (params : Lcnf.binder list) : [`Complex] Flambda_arity.t =
  if not (is_macos_arm64 ())
  then param_arity params
  else
    let kind integers (param : Lcnf.binder) =
      match param.ty with
      | Float | Float32 -> integers, kind_of_ty param.ty
      | Object | Tobject | Tagged | Uint8 | Uint16 | Uint32 | Uint64 | Usize ->
        ( integers + 1,
          if integers < arm64_integer_argument_registers
          then kind_of_ty param.ty
          else c_stack_kind param.ty )
      | Void | Erased ->
        Misc.fatal_errorf
          "Lcnf_types.c_param_arity: parameter %s is not passed to a C function"
          param.hint
    in
    let _, kinds = List.fold_left_map kind 0 params in
    Flambda_arity.create_singletons kinds

let non_void_args (params : Lcnf.binder list) args =
  List.combine params args
  |> List.filter_map (fun ((param : Lcnf.binder), arg) ->
      if Lcnf.ty_is_void param.ty then None else Some arg)

let is_closure_compatible (decl : Lcnf.decl) =
  Lcnf.is_boxed_only decl
  && List.for_all
       (fun (param : Lcnf.binder) -> is_passed_to_extern param.ty)
       decl.params

let flat_suffix_element (ty : Lcnf.ty) : K.Flat_suffix_element.t =
  match ty with
  | Uint8 | Uint16 | Uint32 -> Naked_immediate
  | Uint64 -> Naked_int64
  | Usize -> Naked_nativeint
  | Float -> Naked_float
  | Float32 -> Naked_float32
  | Object | Tobject | Tagged | Erased | Void ->
    Misc.fatal_errorf
      "Lcnf_types: boxed type for an unboxed constructor field (Lcnf.read_file \
       checks the types of scalar fields)"

let narrow_mask (ty : Lcnf.ty) =
  match ty with
  | Uint8 -> Some 0xff
  | Uint16 -> Some 0xffff
  | Uint32 -> Some 0xffff_ffff
  | Object | Tobject | Tagged | Erased | Void | Uint64 | Usize | Float | Float32
    ->
    None

let small_nat digits = int_of_string_opt digits

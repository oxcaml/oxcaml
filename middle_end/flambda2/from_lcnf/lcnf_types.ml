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
module K = Flambda_kind
module KS = Flambda_kind.With_subkind

let kind_of_ty (ty : L.ty) : KS.t =
  match ty with
  | Object | Tobject | Tagged | Erased | Void -> KS.any_value
  | Uint8 | Uint16 | Uint32 -> KS.naked_immediate
  | Uint64 -> KS.naked_int64
  | Usize -> KS.naked_nativeint
  | Float -> KS.naked_float
  | Float32 -> KS.naked_float32

let result_arity ty = Flambda_arity.create_singletons [kind_of_ty ty]

let is_void (ty : L.ty) =
  match ty with
  | Void -> true
  | Object | Tobject | Tagged | Erased | Uint8 | Uint16 | Uint32 | Uint64
  | Usize | Float | Float32 ->
    false

let param_arity (params : L.binder list) : [`Complex] Flambda_arity.t =
  Flambda_arity.create
    (List.map
       (fun (param : L.binder) : _ Flambda_arity.Component_for_creation.t ->
         if is_void param.ty
         then Unboxed_product []
         else Singleton (kind_of_ty param.ty))
       params)

let is_passed_to_extern (ty : L.ty) =
  match ty with
  | Void | Erased -> false
  | Object | Tobject | Tagged | Uint8 | Uint16 | Uint32 | Uint64 | Usize | Float
  | Float32 ->
    true

let extern_params_and_args (params : L.binder list) args =
  List.combine params args
  |> List.filter (fun ((param : L.binder), _) -> is_passed_to_extern param.ty)
  |> List.split

let non_void_args (params : L.binder list) args =
  List.combine params args
  |> List.filter_map (fun ((param : L.binder), arg) ->
      if is_void param.ty then None else Some arg)

let is_boxed_only (decl : L.decl) =
  (not (L.ty_is_scalar decl.result))
  && List.for_all
       (fun (param : L.binder) ->
         not (L.ty_is_scalar param.ty || is_void param.ty))
       decl.params

let is_closure_compatible (decl : L.decl) =
  is_boxed_only decl
  && List.for_all
       (fun (param : L.binder) -> is_passed_to_extern param.ty)
       decl.params

let flat_suffix_element (ty : L.ty) : K.Flat_suffix_element.t =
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

let narrow_mask (ty : L.ty) =
  match ty with
  | Uint8 -> Some 0xff
  | Uint16 -> Some 0xffff
  | Uint32 -> Some 0xffff_ffff
  | Object | Tobject | Tagged | Erased | Void | Uint64 | Usize | Float | Float32
    ->
    None

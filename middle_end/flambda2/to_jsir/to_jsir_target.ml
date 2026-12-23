(******************************************************************************
 *                                  OxCaml                                    *
 *                           Leo Lee, Jane Street                             *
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

open! Jsoo_imports.Import

let machine_width () : Target_system.Machine_width.t =
  match Clflags.jsir_target_exn () with
  | Js -> Thirty_two_no_gc_tag_bit
  | Wasm -> Sixty_four

let set_num_bits () =
  match Clflags.jsir_target_exn () with
  | Js ->
    Targetint.set_num_bits 32;
    Targetnativeint.set_num_bits 32
  | Wasm ->
    Targetint.set_num_bits 63;
    Targetnativeint.set_num_bits 64

let name_constant name : Jsir.constant =
  match Clflags.jsir_target_exn () with
  | Js -> NativeString (Jsir.Native_string.of_string name)
  | Wasm -> String name

let with_void_placeholders arity l ~placeholder =
  List.concat_map
    (function [] -> [placeholder ()] | _ :: _ as components -> components)
    (Flambda_arity.group_by_parameter arity l)

let num_params_with_void_placeholders arity =
  List.length
    (with_void_placeholders arity
       (List.map ignore (Flambda_arity.unarize arity))
       ~placeholder:Fun.id)

let jsir_kind_of_naked_number (kind : Flambda_kind.Naked_number_kind.t) :
    Jsir.Kind.t option =
  match kind with
  | Naked_immediate -> Some Naked_immediate
  | Naked_int8 -> Some Naked_int8
  | Naked_int16 -> Some Naked_int16
  | Naked_int32 -> Some Naked_int32
  | Naked_int64 -> Some Naked_int64
  | Naked_nativeint -> Some Naked_nativeint
  | Naked_float32 -> Some Naked_float32
  | Naked_float -> Some Naked_float
  | Naked_vec128 | Naked_vec256 | Naked_vec512 | Naked_mask ->
    (* No SIMD *)
    None

let jsir_kind (kind : Flambda_kind.t) : Jsir.Kind.t option =
  match kind with
  | Value -> Some Value
  | Naked_number kind -> jsir_kind_of_naked_number kind
  | Region | Rec_info -> None

let jsir_kind_with_subkind (kind : Flambda_kind.With_subkind.t) :
    Jsir.Kind.t option =
  match Flambda_kind.With_subkind.kind kind with
  | Value -> (
    match Flambda_kind.With_subkind.nullable kind with
    | Nullable -> Some Value
    | Non_nullable -> (
      match Flambda_kind.With_subkind.non_null_value_subkind kind with
      | Tagged_immediate -> Some Tagged_immediate
      | Anything | Boxed_float | Boxed_float32 | Boxed_int32 | Boxed_int64
      | Boxed_nativeint | Boxed_vec128 | Boxed_vec256 | Boxed_vec512
      | Boxed_mask | Variant _ | Float_block _ | Float_array | Immediate_array
      | Value_array | Generic_array | Unboxed_float32_array | Untagged_int_array
      | Untagged_int8_array | Untagged_int16_array | Unboxed_int32_array
      | Unboxed_int64_array | Unboxed_nativeint_array | Unboxed_vec128_array
      | Unboxed_vec256_array | Unboxed_vec512_array | Unboxed_mask_array
      | Unboxed_product_array ->
        Some Value))
  | (Naked_number _ | Region | Rec_info) as kind -> jsir_kind kind

let set_kind var kind = Option.iter (Jsir.Var.set_kind var) (jsir_kind kind)

let set_kind_with_subkind var kind =
  Option.iter (Jsir.Var.set_kind var) (jsir_kind_with_subkind kind)

let set_kind_if_unset var kind =
  match Jsir.Var.get_kind var with
  | Some _ -> ()
  | None -> Jsir.Var.set_kind var kind

(* Variables of the unsupported kinds cannot be given a value, as the primitives
   producing them are rejected. *)
let jsir_kind_or_value kind : Jsir.Kind.t =
  match jsir_kind_with_subkind kind with Some kind -> kind | None -> Value

let result_kinds arity =
  List.map jsir_kind_or_value (Flambda_arity.unarize arity)

let result_kind arity : Jsir.Kind.t =
  match result_kinds arity with
  | [kind] -> kind
  | [] | _ :: _ :: _ ->
    (* No result is returned as a dummy value, and several unarised results are
       returned as a block. *)
    Value

let mixed_block_shape shape ~unsupported : Jsir.mixed_block_shape option =
  match Clflags.jsir_target_exn () with
  | Js -> None
  | Wasm ->
    let field_kind kind =
      match jsir_kind kind with Some kind -> kind | None -> unsupported ()
    in
    Some
      (Array.map field_kind (Flambda_kind.Mixed_block_shape.field_kinds shape))

let unboxed_array (kind : Jsir.Kind.t) : Jsir.block_type =
  match Clflags.jsir_target_exn () with
  | Js -> Array
  | Wasm -> Unboxed_array kind

let unboxed_array_kind (kind : Flambda_primitive.Array_kind.t) :
    Jsir.Kind.t option =
  match Clflags.jsir_target_exn () with
  | Js -> None
  | Wasm -> (
    match kind with
    | Naked_ints -> Some Naked_immediate
    | Naked_int8s -> Some Naked_int8
    | Naked_int16s -> Some Naked_int16
    | Naked_int32s -> Some Naked_int32
    | Naked_int64s -> Some Naked_int64
    | Naked_nativeints -> Some Naked_nativeint
    | Naked_float32s -> Some Naked_float32
    | Immediates | Gc_ignorable_values | Values | Naked_floats | Naked_vec128s
    | Naked_vec256s | Naked_vec512s | Naked_masks | Unboxed_product _ ->
      None)

let block_index_kind kind =
  (* See [caml_unboxed_array_get/set]. *)
  match jsir_kind_with_subkind kind with
  | None | Some (Value | Tagged_immediate) -> 0
  | Some Naked_immediate -> 1
  | Some Naked_int8 -> 2
  | Some Naked_int16 -> 3
  | Some Naked_int32 -> 4
  | Some Naked_int64 -> 5
  | Some Naked_nativeint -> 6
  | Some Naked_float32 -> 7
  | Some Naked_float -> 8

let void_placeholder_kind : Jsir.Kind.t = Tagged_immediate

let code_kinds code_metadata =
  let params_arity = Code_metadata.params_arity code_metadata in
  ( with_void_placeholders params_arity
      (List.map jsir_kind_or_value (Flambda_arity.unarize params_arity))
      ~placeholder:(fun () -> void_placeholder_kind),
    result_kind (Code_metadata.result_arity code_metadata) )

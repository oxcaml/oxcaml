(******************************************************************************
 *                                  OxCaml                                    *
 *                           Leo Lee, Jane Street                             *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

let primitive_not_supported prim =
  Misc.fatal_errorf
    "The primitive %a is not supported for JavaScript/WASM compilation."
    Flambda_primitive.print prim

let is_wasm () =
  match Clflags.jsir_target_exn () with Wasm -> true | Js -> false

(** Convert a [Simple.t] into a [Jsir.prim_arg]. *)
let prim_arg ~env ~res simple =
  Simple.pattern_match' simple
    ~var:(fun name ~coercion:_ ->
      let var, res = To_jsir_shared.var ~env ~res name in
      Jsir.Pv var, res)
    ~symbol:(fun symbol ~coercion:_ ->
      let var, res = To_jsir_env.get_symbol_exn env ~res symbol in
      Jsir.Pv var, res)
    ~const:(fun const -> Jsir.Pc (To_jsir_shared.reg_width_const const), res)

let prim_args ~env ~res simples =
  List.fold_right
    (fun simple (args, res) ->
      let arg, res = prim_arg ~env ~res simple in
      arg :: args, res)
    simples ([], res)

let with_int_prefix ~(kind : Flambda_kind.Standard_int.t) ~percent_for_imms op =
  let prefix =
    match kind, percent_for_imms with
    | (Tagged_immediate | Naked_immediate | Naked_int8 | Naked_int16), true ->
      "%int"
    | (Tagged_immediate | Naked_immediate | Naked_int8 | Naked_int16), false ->
      "caml_int"
    | Naked_int32, _ -> "caml_int32"
    | Naked_int64, _ -> "caml_int64"
    | Naked_nativeint, _ -> "caml_nativeint"
  in
  prefix ^ "_" ^ op

let with_float_suffix ~(bitwidth : Flambda_primitive.float_bitwidth) op =
  let suffix =
    match bitwidth with Float32 -> "_float32" | Float64 -> "_float"
  in
  "caml_" ^ op ^ suffix

let bigarray_hint ~(kind : Flambda_primitive.Bigarray_kind.t)
    ~(layout : Flambda_primitive.Bigarray_layout.t) : Optimization_hint.ccall =
  let kind : Optimization_hint.Bigarray.kind =
    match kind with
    | Float16 -> Float16
    | Float32 -> Float32
    | Float32_t -> Float32_t
    | Float64 -> Float64
    | Sint8 -> Int8_signed
    | Uint8 -> Int8_unsigned
    | Sint16 -> Int16_signed
    | Uint16 -> Int16_unsigned
    | Int32 -> Int32
    | Int64 -> Int64
    | Int_width_int -> Int
    | Targetint_width_int -> Nativeint
    | Complex32 -> Complex32
    | Complex64 -> Complex64
  in
  let layout : Optimization_hint.Bigarray.layout =
    match layout with C -> C | Fortran -> Fortran
  in
  (* Flambda inserts the bounds checks itself (see
     [Lambda_to_flambda_primitives.bigarray_access]) *)
  Hint_bigarray { unsafe = true; kind; layout }

let bigstring_hint = bigarray_hint ~kind:Uint8 ~layout:C

(* The unchecked variant ([u] suffix) of a string, bytes or bigstring access
   primitive of at least 16 bits, e.g. [caml_string_get16u], with
   [Hint_unsafe]. *)
type wide_access =
  | Get16
  | Get32
  | Getf32
  | Get64
  | Set16
  | Set32
  | Setf32
  | Set64

let unsafe_string_like_access (value : Flambda_primitive.string_like_value)
    (access : wide_access) : Jsir.prim =
  let op_name =
    match access with
    | Get16 -> "get16"
    | Get32 -> "get32"
    | Getf32 -> "getf32"
    | Get64 -> "get64"
    | Set16 -> "set16"
    | Set32 -> "set32"
    | Setf32 -> "setf32"
    | Set64 -> "set64"
  in
  let unchecked prefix : Jsir.prim =
    Extern (prefix ^ op_name ^ "u", Some Hint_unsafe)
  in
  match value with
  | String -> unchecked "caml_string_"
  | Bytes -> unchecked "caml_bytes_"
  | Bigstring -> (
    match access with
    | Get16 | Get64 | Set16 | Set64 ->
      (* The js_of_ocaml runtime only provides these unchecked variants for
         OCaml >= 5.6. *)
      Extern ("caml_ba_uint8_" ^ op_name, None)
    | Get32 | Getf32 | Set32 | Setf32 -> unchecked "caml_ba_uint8_")

let no_op ~env ~res = None, env, res

let identity ~env ~res x =
  let var, res = To_jsir_shared.simple ~env ~res x in
  Some var, env, res

let unit ~env ~res =
  let var = Jsir.Var.fresh () in
  ( Some var,
    env,
    To_jsir_result.add_instr_exn res (Let (var, Constant (Int Targetint.zero)))
  )

(* We only place debug events around primitives that are compiled to runtime
   calls by JSOO. *)
let is_runtime_call (prim : Jsir.prim) =
  match prim with
  | Extern (name, _) -> not (String.starts_with ~prefix:"%" name)
  | Vectlength _ | Array_get | Not | IsInt _ | Eq | Neq | Lt | Le | Ult -> false

let use_prim0 ~env ~res prim args =
  let expr : Jsir.expr = Prim (prim, args) in
  let var = Jsir.Var.fresh () in
  let instr : Jsir.instr = Let (var, expr) in
  let res =
    if is_runtime_call prim
    then To_jsir_result.add_call_exn res instr
    else To_jsir_result.add_instr_exn res instr
  in
  var, env, res

let use_prim ~env ~res prim args =
  let var, env, res = use_prim0 ~env ~res prim args in
  Some var, env, res

let use_prim0' ~env ~res prim simples =
  let args, res = prim_args ~env ~res simples in
  use_prim0 ~env ~res prim args

let use_prim' ~env ~res prim simples =
  let args, res = prim_args ~env ~res simples in
  use_prim ~env ~res prim args

let delayed_tag ~env simple =
  Simple.pattern_match' simple
    ~var:(fun name ~coercion:_ -> To_jsir_env.delayed_tag env name)
    ~symbol:(fun _ ~coercion:_ -> None)
    ~const:(fun _ -> None)

let tag_immediate ~env ~res x =
  let prim = Jsir.Number_conversion.prim Tag_immediate in
  match Clflags.jsir_target_exn (), prim_arg ~env ~res x with
  | Wasm, (Pv naked, res) ->
    let tagged, env, res = use_prim0 ~env ~res prim [Pv naked] in
    Some tagged, To_jsir_env.add_naked_immediate env ~tagged ~naked, res
  | Wasm, ((Pc _ as arg), res) | Js, (arg, res) -> use_prim ~env ~res prim [arg]

let untag_immediate ~env ~res x =
  let prim = Jsir.Number_conversion.prim Untag_immediate in
  match delayed_tag ~env x with
  | Some naked -> Some naked, env, res
  | None -> (
    match Clflags.jsir_target_exn (), prim_arg ~env ~res x with
    | Wasm, (Pv tagged, res) -> (
      match To_jsir_env.naked_immediate env tagged with
      | Some naked -> Some naked, env, res
      | None ->
        let naked, env, res = use_prim0 ~env ~res prim [Pv tagged] in
        Jsir.Var.set_kind naked Naked_immediate;
        Some naked, To_jsir_env.add_naked_immediate env ~tagged ~naked, res)
    | Wasm, ((Pc _ as arg), res) | Js, (arg, res) ->
      use_prim ~env ~res prim [arg])

let untagged_arg ~env ~res simple : Jsir.prim_arg * _ * _ =
  match Clflags.jsir_target_exn (), prim_arg ~env ~res simple with
  | Wasm, (Pv _, _) -> (
    match untag_immediate ~env ~res simple with
    | Some naked, env, res -> Pv naked, env, res
    | None, _, _ -> Misc.fatal_error "To_jsir_primitive.untagged_arg")
  | Wasm, ((Pc _ as arg), res) | Js, (arg, res) -> arg, env, res

let tag_int_result ~env ~res var =
  match Clflags.jsir_target_exn () with
  | Js -> Some var, env, res
  | Wasm ->
    Jsir.Var.set_kind var Naked_immediate;
    let tagged, env, res =
      use_prim0 ~env ~res (Jsir.Number_conversion.prim Tag_immediate) [Pv var]
    in
    Some tagged, To_jsir_env.add_naked_immediate env ~tagged ~naked:var, res

(* Smallints ([Naked_int8] and [Naked_int16]) are 32-bit integers that are
   always kept sign-extended, as in bytecode and Cmm. Operations whose result
   might not fit must therefore be followed by [sign_extend]. *)
let smallint_bits (kind : Flambda_kind.Standard_int.t) =
  match kind with
  | Naked_int8 -> Some 8
  | Naked_int16 -> Some 16
  | Tagged_immediate | Naked_immediate | Naked_int32 | Naked_int64
  | Naked_nativeint ->
    None

let tagged_as_int (kind : Flambda_kind.Standard_int.t) =
  match kind, Clflags.jsir_target_exn () with
  | Tagged_immediate, Wasm -> true
  | Tagged_immediate, Js
  | ( ( Naked_immediate | Naked_int8 | Naked_int16 | Naked_int32 | Naked_int64
      | Naked_nativeint ),
      (Js | Wasm) ) ->
    false

let int_const n : Jsir.prim_arg = Pc (Int (Targetint.of_int_exn n))

let sign_extend ~env ~res ~bits (x : Jsir.prim_arg) =
  let shift = int_const (Targetint.num_bits () - bits) in
  let shifted, env, res =
    use_prim0 ~env ~res (Extern ("%int_lsl", None)) [x; shift]
  in
  use_prim ~env ~res (Extern ("%int_asr", None)) [Pv shifted; shift]

let zero_extend ~env ~res ~bits (x : Jsir.prim_arg) =
  let mask = int_const ((1 lsl bits) - 1) in
  use_prim0 ~env ~res (Extern ("%int_and", None)) [x; mask]

(* Flip the sign bit of [x], so that the signed ordering of the result is the
   unsigned ordering of [x]. Not for smallints, which should be zero-extended
   instead. *)
let flip_sign_bit ~env ~res ~(kind : Flambda_kind.Standard_int.t)
    (x : Jsir.prim_arg) =
  let min_int : Jsir.constant =
    match kind with
    | Tagged_immediate | Naked_immediate | Naked_int8 | Naked_int16 ->
      Int (Targetint.min_int ())
    | Naked_int32 -> Int32 Int32.min_int
    | Naked_int64 -> Int64 Int64.min_int
    | Naked_nativeint -> NativeInt (Targetnativeint.min_int ())
  in
  use_prim0 ~env ~res
    (Extern (with_int_prefix ~kind "xor" ~percent_for_imms:true, None))
    [x; Pc min_int]

(* Flambda lowers block index accesses to a (naked int64) byte offset from the
   first field of a block, where every unarised field is 8 bytes wide (see
   [Lambda.array_element_size_in_bytes]). JSIR blocks have one slot per field,
   so the field index is the byte offset divided by 8.

   The base may be null, in which case the offset is a raw address (an external
   pointer). As in bytecode, this is unsupported and raises [Failure] at
   runtime; see [caml_check_idx_base] in the JS runtime.

   The base may also be a string, bytes or one-dimensional bigarray of bytes, in
   which case the field index is the position of a byte. Only accesses to naked
   int8s can have such a base, whether through a block index or a pointer (as
   for the string-like indices of [caml_get_idx_bytecode] and
   [caml_set_idx_bytecode]). They go through [caml_idx_base_get_int8] and
   [caml_idx_base_set_int8] in the runtime, which dispatch on the base.

   The byte offset of a field of a large base may not fit in the integers of
   JavaScript, which are 32 bits wide, even though its index does. The high bits
   of the index are then taken from the upper half of the offset. *)
let field_index_of_byte_offset ~env ~res offset =
  let offset, res = prim_arg ~env ~res offset in
  let low, env, res =
    use_prim0 ~env ~res (Extern ("caml_int64_to_int", None)) [offset]
  in
  let index, env, res =
    use_prim0 ~env ~res (Extern ("%int_lsr", None)) [Pv low; int_const 3]
  in
  match Clflags.jsir_target_exn () with
  | Wasm -> index, env, res
  | Js ->
    let high, env, res =
      use_prim0 ~env ~res (Extern ("caml_int64_hi32", None)) [offset]
    in
    let high, env, res =
      use_prim0 ~env ~res
        (Extern ("%int_lsl", None))
        [Pv high; int_const (Targetint.num_bits () - 3)]
    in
    use_prim0 ~env ~res (Extern ("%int_or", None)) [Pv index; Pv high]

(* The index of a string-like access. Flambda gives this as a naked nativeint,
   which are ints in JavaScript but boxed 64-bit integers in WASM. *)
let string_like_index ~env ~res index : Jsir.prim_arg * _ * _ =
  let index, res = prim_arg ~env ~res index in
  match Clflags.jsir_target_exn () with
  | Js -> index, env, res
  | Wasm -> (
    match index with
    | Pc (NativeInt n) ->
      ( Pc (Int (Targetint.of_int64_truncate (Targetnativeint.to_int64 n))),
        env,
        res )
    | Pc
        ( String _ | NativeString _ | Float _ | Float32 _ | Float_array _
        | Int _ | Int32 _ | Int64 _ | Tuple _ | Null_ )
    | Pv _ ->
      let index, env, res =
        use_prim0 ~env ~res (Extern ("caml_nativeint_to_int", None)) [index]
      in
      Pv index, env, res)

let checked_block_index_base ~env ~res base =
  let base, res = prim_arg ~env ~res base in
  use_prim0 ~env ~res (Extern ("caml_check_idx_base", None)) [base]

let block_index_access ~kind name args : Jsir.prim * Jsir.prim_arg list =
  match Clflags.jsir_target_exn () with
  | Js -> Extern ("caml_array_unsafe_" ^ name, None), args
  | Wasm ->
    ( Extern ("caml_block_index_" ^ name, None),
      args @ [int_const (To_jsir_target.block_index_kind kind)] )

let is_naked_int8 (kind : Flambda_kind.With_subkind.t) =
  match Flambda_kind.With_subkind.kind kind with
  | Naked_number Naked_int8 -> true
  | Value
  | Naked_number
      ( Naked_immediate | Naked_float32 | Naked_float | Naked_int16
      | Naked_int32 | Naked_int64 | Naked_nativeint | Naked_vec128
      | Naked_vec256 | Naked_vec512 | Naked_mask )
  | Region | Rec_info ->
    false

let read_offset ~env ~res ~kind ~base ~offset =
  if is_naked_int8 kind
  then
    let base, res = prim_arg ~env ~res base in
    let index, env, res = field_index_of_byte_offset ~env ~res offset in
    use_prim ~env ~res (Extern ("caml_idx_base_get_int8", None)) [base; Pv index]
  else
    let base, env, res = checked_block_index_base ~env ~res base in
    let index, env, res = field_index_of_byte_offset ~env ~res offset in
    let prim, args = block_index_access ~kind "get" [Pv base; Pv index] in
    use_prim ~env ~res prim args

let write_offset ~env ~res ~kind ~base ~offset new_value =
  if is_naked_int8 kind
  then
    let base, res = prim_arg ~env ~res base in
    let index, env, res = field_index_of_byte_offset ~env ~res offset in
    let new_value, res = prim_arg ~env ~res new_value in
    use_prim ~env ~res
      (Extern ("caml_idx_base_set_int8", None))
      [base; Pv index; new_value]
  else
    let base, env, res = checked_block_index_base ~env ~res base in
    let index, env, res = field_index_of_byte_offset ~env ~res offset in
    let new_value, res = prim_arg ~env ~res new_value in
    let prim, args =
      block_index_access ~kind "set" [Pv base; Pv index; new_value]
    in
    use_prim ~env ~res prim args

let atomic_field ~env ~res
    (offset_units : Flambda_primitive.atomic_offset_units) extern_name ~base
    ~offset rest =
  let (base : Jsir.prim_arg), (offset : Jsir.prim_arg), env, res =
    match offset_units with
    | Field_index ->
      let base, res = prim_arg ~env ~res base in
      let offset, res = prim_arg ~env ~res offset in
      base, offset, env, res
    | Byte_offset ->
      let base, env, res = checked_block_index_base ~env ~res base in
      let index, env, res = field_index_of_byte_offset ~env ~res offset in
      Pv base, Pv index, env, res
  in
  let rest, res = prim_args ~env ~res rest in
  use_prim ~env ~res (Extern (extern_name, None)) (base :: offset :: rest)

let nullary_exn ~env ~res ~prim (f : Flambda_primitive.nullary_primitive) =
  (* CR-someday selee: we should be able to stop passing in [unit] to nullary
     primitives once we drop bytecode support, by modifying the JSOO runtime. *)
  let use_prim' name =
    use_prim ~env ~res (Extern (name, None)) [Pc (Int Targetint.zero)]
  in
  match f with
  | Invalid _ -> use_prim ~env ~res (Extern ("caml_invalid_primitive", None)) []
  | Optimised_out _ ->
    (* For phantom lets, which are kept around for debugging information for
       pieces of code that were optimised away. *)
    no_op ~env ~res
  | Probe_is_enabled _ -> primitive_not_supported prim
  | Enter_inlined_apply _ ->
    (* CR selee: we should eventually use this debuginfo *)
    no_op ~env ~res
  | Dls_get -> use_prim' "caml_domain_dls_get"
  | Tls_get -> use_prim' "caml_domain_tls_get"
  | Domain_index -> use_prim' "caml_ml_domain_index"
  | Thread_self_id -> use_prim' "caml_ml_thread_self_id"
  | Poll ->
    (* See [parse_bytecode.ml] in jsoo - treated as a noop *)
    no_op ~env ~res
  | Cpu_relax -> use_prim' "caml_ml_domain_cpu_relax"

(* [x] must be a block. *)
let get_tag ~env ~res x =
  let x, res = prim_arg ~env ~res x in
  use_prim0 ~env ~res (Extern ("%direct_obj_tag", None)) [x]

let mixed_block_shape ~prim shape =
  To_jsir_target.mixed_block_shape shape ~unsupported:(fun () ->
      primitive_not_supported prim)

let block_access_kind_exn ~prim (kind : Flambda_primitive.Block_access_kind.t) :
    Jsir.field_type =
  match kind with
  | Values _ -> Non_float
  | Naked_floats _ -> Float
  | Mixed
      { field_kind =
          Flat_suffix (Naked_vec128 | Naked_vec256 | Naked_vec512 | Naked_mask);
        _
      } ->
    primitive_not_supported prim
  | Mixed
      { field_kind =
          ( Value_prefix _
          | Flat_suffix
              ( Naked_float | Naked_float32 | Naked_immediate | Naked_int8
              | Naked_int16 | Naked_int32 | Naked_int64 | Naked_nativeint ) );
        shape;
        _
      } -> (
    match mixed_block_shape ~prim shape with
    | Some shape -> Mixed shape
    | None -> Non_float)

type unboxed_array_access =
  | Load of Flambda_primitive.Array_load_kind.t
  | Set of Flambda_primitive.Array_set_kind.t

let unboxed_array_access_kind_exn ~prim (kind : Flambda_primitive.Array_kind.t)
    access : Jsir.Kind.t =
  let access_kind : Flambda_primitive.Array_kind.t option =
    match access with
    | Load Naked_float32s | Set Naked_float32s -> Some Naked_float32s
    | Load Naked_ints | Set Naked_ints -> Some Naked_ints
    | Load Naked_int8s | Set Naked_int8s -> Some Naked_int8s
    | Load Naked_int16s | Set Naked_int16s -> Some Naked_int16s
    | Load Naked_int32s | Set Naked_int32s -> Some Naked_int32s
    | Load Naked_int64s | Set Naked_int64s -> Some Naked_int64s
    | Load Naked_nativeints | Set Naked_nativeints -> Some Naked_nativeints
    | Load
        ( Immediates | Gc_ignorable_values | Values | Naked_floats
        | Naked_vec128s | Naked_vec256s | Naked_vec512s | Naked_masks )
    | Set
        ( Immediates | Gc_ignorable_values | Values _ | Naked_floats
        | Naked_vec128s | Naked_vec256s | Naked_vec512s | Naked_masks ) ->
      None
  in
  match To_jsir_target.unboxed_array_kind kind, access_kind with
  | Some jsir_kind, Some access_kind
    when Flambda_primitive.Array_kind.compare kind access_kind = 0 ->
    jsir_kind
  | (Some _ | None), (Some _ | None) ->
    (* A vector load or store *)
    primitive_not_supported prim

let check_my_closure ~env x =
  (* It is not possible to project values out of other functions' closures in
     Jsoo, but certain inlining simplifications in Flambda may cause this. For
     now we disable inlining so this case should never occur. *)
  Simple.pattern_match' x
    ~var:(fun name ~coercion:_ ->
      if not (To_jsir_env.is_my_closure env name)
      then
        Misc.fatal_error
          "Trying to project from a closure that doesn't belong to the body of \
           the function being translated")
    ~symbol:(fun _symbol ~coercion:_ ->
      (* CR selee: We should check here that this is indeed the correct closure
         symbol for the current function being translated, but we don't yet keep
         track of this. We plan to refactor the handling of closures and pieces
         of code so that we only translate the code once we see the
         corresponding closure (treating each closure as a new instance of the
         code), which should make this check much easier. For now, we assume
         that we have the correct symbol. *)
      ())
    ~const:(fun const ->
      Misc.fatal_errorf
        "Trying to project from a closure, but found a constant %a (must be a \
         closure variable or symbol)"
        Reg_width_const.print const)

(* Projections involving dead slots (absent from every set of closures) are
   unreachable, as in [To_cmm]. *)
let projection_from_dead_slot ~env ~res =
  use_prim ~env ~res
    (Extern ("caml_invalid_expr", None))
    [Pc (To_jsir_target.name_constant "projection from a dead closure slot")]

let bind_expr ~env ~res (expr : Jsir.expr) =
  let var = Jsir.Var.fresh () in
  Some var, env, To_jsir_result.add_instr_exn res (Let (var, expr))

let project_function_slot ~env ~res ~move_from ~move_to x =
  match Clflags.jsir_target_exn () with
  | Js ->
    check_my_closure ~env x;
    Some (To_jsir_env.get_function_slot_exn env move_to), env, res
  | Wasm -> (
    match
      ( To_jsir_env.function_slot_offset env move_from,
        To_jsir_env.function_slot_offset env move_to )
    with
    | Some move_from, Some move_to ->
      let closure, res = To_jsir_shared.simple ~env ~res x in
      bind_expr ~env ~res
        (Project_function_slot { closure; move_from; move_to })
    | None, (Some _ | None) | Some _, None ->
      projection_from_dead_slot ~env ~res)

let project_value_slot ~env ~res ~project_from ~value_slot x =
  match Clflags.jsir_target_exn () with
  | Js ->
    check_my_closure ~env x;
    Some (To_jsir_env.get_value_slot_exn env value_slot), env, res
  | Wasm -> (
    match
      ( To_jsir_env.function_slot_offset env project_from,
        To_jsir_env.value_slot_offset env value_slot )
    with
    | Some project_from, Some value_slot ->
      let closure, res = To_jsir_shared.simple ~env ~res x in
      bind_expr ~env ~res
        (Project_value_slot { closure; project_from; value_slot })
    | None, (Some _ | None) | Some _, None ->
      projection_from_dead_slot ~env ~res)

let boxable_number (kind : Flambda_kind.Boxable_number.t) :
    Jsir.Number_conversion.number option =
  match kind with
  | Naked_float -> Some Float
  | Naked_float32 -> Some Float32
  | Naked_int32 -> Some Int32
  | Naked_int64 -> Some Int64
  | Naked_nativeint -> Some Nativeint
  | Naked_vec128 | Naked_vec256 | Naked_vec512 | Naked_mask ->
    (* No SIMD *)
    None

let number_conversion ~env ~res conversion x =
  use_prim' ~env ~res (Jsir.Number_conversion.prim conversion) [x]

let unary_exn ~env ~res ~prim (f : Flambda_primitive.unary_primitive) x =
  let use_prim' prim = use_prim' ~env ~res prim [x] in
  match f with
  | Block_load { kind; mut = _; field } ->
    let var = Jsir.Var.fresh () in
    let expr, res =
      match prim_arg ~env ~res x with
      | Pv v, res ->
        ( Jsir.Field
            (v, Target_ocaml_int.to_int field, block_access_kind_exn ~prim kind),
          res )
      | Pc _, _res -> Misc.fatal_error "Block_load on constant"
    in
    Some var, env, To_jsir_result.add_instr_exn res (Let (var, expr))
  | Duplicate_block _ | Duplicate_array _ | Obj_dup _ ->
    use_prim' (Extern ("caml_obj_dup", None))
  | Is_int { variant_only } -> use_prim' (IsInt { variant_only })
  | Is_null ->
    let x, res = prim_arg ~env ~res x in
    use_prim ~env ~res Eq [x; Pc Null_]
  | Get_tag ->
    let var, env, res = get_tag ~env ~res x in
    Some var, env, res
  | Array_length kind -> (
    let unboxed_array =
      match kind with
      | Array_kind kind -> To_jsir_target.unboxed_array_kind kind
      | Float_array_opt_dynamic -> None
    in
    match unboxed_array with
    | Some kind ->
      let var, env, res =
        use_prim0' ~env ~res (Jsir.Unboxed_array.prim kind Length) [x]
      in
      tag_int_result ~env ~res var
    | None ->
      let kind : Optimization_hint.array_kind =
        match kind with
        | Float_array_opt_dynamic -> Generic
        | Array_kind Naked_floats -> Float
        | Array_kind
            ( Immediates | Gc_ignorable_values | Values | Naked_float32s
            | Naked_ints | Naked_int8s | Naked_int16s | Naked_int32s
            | Naked_int64s | Naked_nativeints | Naked_masks | Unboxed_product _
              ) ->
          (* In JavaScript, every array other than a flat float array is an
             ordinary block (see [Make_array]) *)
          Value
        | Array_kind (Naked_vec128s | Naked_vec256s | Naked_vec512s) ->
          (* No SIMD *)
          primitive_not_supported prim
      in
      let var, env, res = use_prim0' ~env ~res (Vectlength kind) [x] in
      tag_int_result ~env ~res var)
  | Bigarray_length { dimension } ->
    let x, res = prim_arg ~env ~res x in
    use_prim ~env ~res
      (Extern ("caml_ba_dim", None))
      [x; int_const (dimension - 1)]
  | String_length _ -> use_prim' (Extern ("caml_ml_string_length", None))
  | Int_as_pointer _ -> use_prim' (Extern ("caml_int_as_pointer", None))
  | Opaque_identity { middle_end_only = true; kind = _ } -> identity ~env ~res x
  | Opaque_identity { middle_end_only = false; kind : Flambda_kind.t = _ } ->
    (* CR selee: treating these as the identity for now *)
    identity ~env ~res x
  | Int_arith (kind, Not) -> (
    let extern_name = with_int_prefix ~kind "xor" ~percent_for_imms:true in
    let minus_one =
      Reg_width_const.of_int_of_kind
        (To_jsir_target.machine_width ())
        (Flambda_kind.Standard_int.to_kind kind)
        (-1)
      |> To_jsir_shared.reg_width_const
    in
    let prim : Jsir.prim = Extern (extern_name, None) in
    match kind with
    | Tagged_immediate ->
      let x, env, res = untagged_arg ~env ~res x in
      let var, env, res = use_prim0 ~env ~res prim [x; Pc minus_one] in
      tag_int_result ~env ~res var
    | Naked_immediate | Naked_int8 | Naked_int16 | Naked_int32 | Naked_int64
    | Naked_nativeint ->
      let x, res = prim_arg ~env ~res x in
      use_prim ~env ~res prim [x; Pc minus_one])
  | Int_arith (kind, Swap_byte_endianness) -> (
    match kind with
    | Naked_int8 -> identity ~env ~res x
    | Naked_int16 ->
      (* The swap might change the sign, so we need to sign-extend to maintain
         our representation invariant (see [sign_extend]). *)
      let var, env, res =
        use_prim0' ~env ~res (Extern ("caml_bswap16", None)) [x]
      in
      sign_extend ~env ~res ~bits:16 (Pv var)
    | Naked_immediate | Tagged_immediate ->
      use_prim' (Extern ("caml_bswap16", None))
    | Naked_int32 -> use_prim' (Extern ("caml_int32_bswap", None))
    | Naked_int64 -> use_prim' (Extern ("caml_int64_bswap", None))
    | Naked_nativeint -> use_prim' (Extern ("caml_nativeint_bswap", None)))
  | Float_arith (bitwidth, op) ->
    let op_name = match op with Abs -> "abs" | Neg -> "neg" in
    let extern_name = with_float_suffix ~bitwidth op_name in
    use_prim' (Extern (extern_name, None))
  | Num_conv { src; dst } -> (
    let use_prim' prim =
      match src with
      | Tagged_immediate ->
        let x, env, res = untagged_arg ~env ~res x in
        use_prim ~env ~res prim [x]
      | Naked_immediate | Naked_int8 | Naked_int16 | Naked_int32 | Naked_int64
      | Naked_nativeint | Naked_float32 | Naked_float ->
        use_prim' prim
    in
    let caml_of src dst =
      use_prim' (Extern (Format.sprintf "caml_%s_of_%s" src dst, None))
    in
    let caml_of_bytecode src dst =
      use_prim' (Extern (Format.sprintf "caml_%s_of_%s_bytecode" src dst, None))
    in
    let caml_to src dst =
      use_prim' (Extern (Format.sprintf "caml_%s_to_%s" src dst, None))
    in
    let caml_to_bytecode src dst =
      use_prim' (Extern (Format.sprintf "caml_%s_to_%s_bytecode" src dst, None))
    in
    (* Narrowing conversions to smallints: convert to a 32-bit integer first (if
       needed) and then sign-extend. *)
    let narrow ~bits =
      let x, env, res =
        match src with
        | Tagged_immediate -> untagged_arg ~env ~res x
        | Naked_immediate | Naked_int8 | Naked_int16 | Naked_int32 | Naked_int64
        | Naked_nativeint | Naked_float32 | Naked_float ->
          let x, res = prim_arg ~env ~res x in
          x, env, res
      in
      sign_extend ~env ~res ~bits x
    in
    let narrow_via extern_name ~bits =
      let var, env, res =
        use_prim0' ~env ~res (Extern (extern_name, None)) [x]
      in
      sign_extend ~env ~res ~bits (Pv var)
    in
    (* In WebAssembly, an integer result is a naked immediate, which is
       tagged. *)
    let tag_result (var, env, res) =
      match var, dst with
      | Some var, Tagged_immediate -> tag_int_result ~env ~res var
      | ( Some _,
          ( Naked_immediate | Naked_int8 | Naked_int16 | Naked_int32
          | Naked_int64 | Naked_nativeint | Naked_float32 | Naked_float ) )
      | None, _ ->
        var, env, res
    in
    let caml_of src dst = tag_result (caml_of src dst) in
    let caml_to src dst = tag_result (caml_to src dst) in
    match src, dst with
    | (Naked_int8 | Naked_int16), Tagged_immediate when is_wasm () ->
      tag_immediate ~env ~res x
    | Tagged_immediate, Naked_immediate when is_wasm () ->
      untag_immediate ~env ~res x
    | Naked_immediate, Tagged_immediate when is_wasm () ->
      tag_immediate ~env ~res x
    | Naked_int8, (Naked_int8 | Naked_int16 | Tagged_immediate | Naked_immediate)
    | Naked_int16, (Naked_int16 | Tagged_immediate | Naked_immediate) ->
      (* Smallints are kept sign-extended, so widening is the identity *)
      identity ~env ~res x
    | (Naked_int8 | Naked_int16), Naked_int32 -> caml_of "int32" "int"
    | (Naked_int8 | Naked_int16), Naked_nativeint -> caml_of "nativeint" "int"
    | (Naked_int8 | Naked_int16), Naked_int64 -> caml_of "int64" "int"
    | (Naked_int8 | Naked_int16), Naked_float -> caml_of "float" "int"
    | (Naked_int8 | Naked_int16), Naked_float32 -> caml_of "float32" "int"
    | (Tagged_immediate | Naked_immediate | Naked_int16), Naked_int8 ->
      narrow ~bits:8
    | (Tagged_immediate | Naked_immediate), Naked_int16 -> narrow ~bits:16
    | Naked_int32, Naked_int8 -> narrow_via "caml_int32_to_int" ~bits:8
    | Naked_int32, Naked_int16 -> narrow_via "caml_int32_to_int" ~bits:16
    | Naked_nativeint, Naked_int8 -> narrow_via "caml_nativeint_to_int" ~bits:8
    | Naked_nativeint, Naked_int16 ->
      narrow_via "caml_nativeint_to_int" ~bits:16
    | Naked_int64, Naked_int8 -> narrow_via "caml_int64_to_int" ~bits:8
    | Naked_int64, Naked_int16 -> narrow_via "caml_int64_to_int" ~bits:16
    | Naked_float, Naked_int8 -> narrow_via "caml_int_of_float" ~bits:8
    | Naked_float, Naked_int16 -> narrow_via "caml_int_of_float" ~bits:16
    | Naked_float32, Naked_int8 -> narrow_via "caml_int_of_float32" ~bits:8
    | Naked_float32, Naked_int16 -> narrow_via "caml_int_of_float32" ~bits:16
    | (Tagged_immediate | Naked_immediate), (Tagged_immediate | Naked_immediate)
    | Naked_float32, Naked_float32
    | Naked_float, Naked_float
    | Naked_int32, Naked_int32
    | Naked_int64, Naked_int64
    | Naked_nativeint, Naked_nativeint ->
      identity ~env ~res x
    | (Tagged_immediate | Naked_immediate), Naked_float32 ->
      caml_of "float32" "int"
    | (Tagged_immediate | Naked_immediate), Naked_float -> caml_of "float" "int"
    | (Tagged_immediate | Naked_immediate), Naked_int32 -> caml_of "int32" "int"
    | (Tagged_immediate | Naked_immediate), Naked_int64 -> caml_of "int64" "int"
    | (Tagged_immediate | Naked_immediate), Naked_nativeint ->
      caml_of "nativeint" "int"
    | Naked_float32, (Tagged_immediate | Naked_immediate) ->
      caml_of "int" "float32"
    | Naked_float32, Naked_float -> caml_of "float" "float32"
    | Naked_float32, Naked_int32 -> caml_of "int32" "float32"
    | Naked_float32, Naked_int64 -> caml_to_bytecode "float32" "int64"
    | Naked_float32, Naked_nativeint -> caml_of "nativeint" "float32"
    | Naked_float, (Tagged_immediate | Naked_immediate) -> caml_of "int" "float"
    | Naked_float, Naked_float32 -> caml_of "float32" "float"
    | Naked_float, Naked_int32 -> caml_of "int32" "float"
    | Naked_float, Naked_int64 -> caml_of "int64" "float"
    | Naked_float, Naked_nativeint -> caml_of "nativeint" "float"
    | Naked_int32, (Tagged_immediate | Naked_immediate) -> caml_to "int32" "int"
    | Naked_int32, Naked_float32 -> caml_of "float32" "int32"
    | Naked_int32, Naked_float -> caml_to "int32" "float"
    | Naked_int32, Naked_int64 -> caml_of "int64" "int32"
    | Naked_int32, Naked_nativeint -> caml_of "nativeint" "int32"
    | Naked_int64, (Tagged_immediate | Naked_immediate) -> caml_to "int64" "int"
    | Naked_int64, Naked_float32 -> caml_of_bytecode "float32" "int64"
    | Naked_int64, Naked_float -> caml_to "int64" "float"
    | Naked_int64, Naked_int32 -> caml_to "int64" "int32"
    | Naked_int64, Naked_nativeint -> caml_to "int64" "nativeint"
    | Naked_nativeint, (Tagged_immediate | Naked_immediate) ->
      caml_to "nativeint" "int"
    | Naked_nativeint, Naked_float32 -> caml_of "float32" "nativeint"
    | Naked_nativeint, Naked_float -> caml_to "nativeint" "float"
    | Naked_nativeint, Naked_int32 -> caml_to "nativeint" "int32"
    | Naked_nativeint, Naked_int64 -> caml_of "int64" "nativeint")
  | Boolean_not Naked_bool -> use_prim' Not
  | Boolean_not Tagged_bool ->
    let x, env, res = untagged_arg ~env ~res x in
    let var, env, res = use_prim0 ~env ~res Not [x] in
    tag_int_result ~env ~res var
  | Reinterpret_64_bit_word reinterpret -> (
    let int63 ~bytecode_name lower =
      match Clflags.jsir_target_exn () with
      | Wasm -> lower ()
      | Js -> use_prim' (Extern (bytecode_name, None))
    in
    let one : Jsir.prim_arg = Pc (Int64 1L) in
    match reinterpret with
    | Unboxed_int64_as_unboxed_float64 ->
      use_prim' (Extern ("caml_int64_float_of_bits", None))
    | Unboxed_float64_as_unboxed_int64 ->
      use_prim' (Extern ("caml_int64_bits_of_float", None))
    | Unboxed_int64_as_tagged_int63 ->
      int63 ~bytecode_name:"caml_reinterpret_unboxed_int64_as_tagged_int63"
        (fun () ->
          let x, res = prim_arg ~env ~res x in
          let shifted, env, res =
            use_prim0 ~env ~res
              (Extern ("caml_int64_shift_right", None))
              [x; int_const 1]
          in
          use_prim ~env ~res (Extern ("caml_int64_to_int", None)) [Pv shifted])
    | Tagged_int63_as_unboxed_int64 ->
      int63 ~bytecode_name:"caml_reinterpret_tagged_int63_as_unboxed_int64"
        (fun () ->
          let n, env, res =
            use_prim0' ~env ~res (Extern ("caml_int64_of_int", None)) [x]
          in
          let shifted, env, res =
            use_prim0 ~env ~res
              (Extern ("caml_int64_shift_left", None))
              [Pv n; int_const 1]
          in
          use_prim ~env ~res (Extern ("caml_int64_or", None)) [Pv shifted; one])
    )
  | Reinterpret_32_bit_word Unboxed_int32_as_unboxed_float32 ->
    use_prim' (Extern ("caml_float32_of_bits_bytecode", None))
  | Reinterpret_32_bit_word Unboxed_float32_as_unboxed_int32 ->
    use_prim' (Extern ("caml_float32_to_bits_bytecode", None))
  | Reinterpret_boxed_vector -> identity ~env ~res x
  | Box_number (kind, _alloc_mode) -> (
    match boxable_number kind with
    | Some number -> number_conversion ~env ~res (Box number) x
    | None -> identity ~env ~res x)
  | Unbox_number kind -> (
    match boxable_number kind with
    | Some number -> number_conversion ~env ~res (Unbox number) x
    | None -> identity ~env ~res x)
  | Tag_immediate -> tag_immediate ~env ~res x
  | Untag_immediate -> untag_immediate ~env ~res x
  | Project_function_slot { move_from; move_to } ->
    project_function_slot ~env ~res ~move_from ~move_to x
  | Project_value_slot { project_from; value_slot } ->
    project_value_slot ~env ~res ~project_from ~value_slot x
  | Is_boxed_float -> (
    match Clflags.jsir_target_exn () with
    | Js ->
      (* A boxed float is a plain number in JavaScript, so they can't be
         distinguished, but the JSOO runtime already puts floats in ordinary
         arrays ([caml_array_make]), so we return [false] according to this
         convention. *)
      let var = Jsir.Var.fresh () in
      let expr : Jsir.expr = Constant (Int Targetint.zero) in
      Some var, env, To_jsir_result.add_instr_exn res (Let (var, expr))
    | Wasm -> use_prim' (Extern ("caml_is_boxed_float", None)))
  | Is_flat_float_array -> (
    match Clflags.jsir_target_exn () with
    | Js ->
      (* Flambda tests this to choose between the [Naked_floats] and [Values]
         versions of an operation on an array whose kind is not known
         statically. In JavaScript, a flat float array is an ordinary array of
         numbers that only differs by its tag, and both versions compile to the
         same code, so we always choose the [Values] one, and JSOO removes the
         other. *)
      let var = Jsir.Var.fresh () in
      let expr : Jsir.expr = Constant (Int Targetint.zero) in
      Some var, env, To_jsir_result.add_instr_exn res (Let (var, expr))
    | Wasm -> use_prim' (Extern ("%is_float_array", None)))
  | End_region _ | End_try_region _ -> no_op ~env ~res
  | Get_header -> use_prim' (Extern ("caml_get_header", None))
  | Peek _ ->
    (* Unsupported in bytecode *)
    primitive_not_supported prim
  | Make_lazy { lazy_tag; alloc_region = _ } ->
    let tag = Flambda_primitive.Lazy_block_tag.to_tag lazy_tag in
    let expr, env, res =
      To_jsir_shared.block ~env ~res ~tag ~mut:Mutable ~fields:[x] ()
    in
    let var = Jsir.Var.fresh () in
    Some var, env, To_jsir_result.add_instr_exn res (Let (var, expr))

let binary_exn ~env ~res ~prim (f : Flambda_primitive.binary_primitive) x y =
  let use_prim' prim = use_prim' ~env ~res prim [x; y] in
  (* For primitives which take [y] as an integer. *)
  let use_prim_with_int' prim =
    let x, res = prim_arg ~env ~res x in
    let y, env, res = untagged_arg ~env ~res y in
    use_prim ~env ~res prim [x; y]
  in
  match f with
  | Block_set { kind; init = _; field } ->
    let x, res =
      match prim_arg ~env ~res x with
      | Pv x, res -> x, res
      | Pc _, _res -> Misc.fatal_error "Block_set on constant"
    in
    let y, res = To_jsir_shared.simple ~env ~res y in
    let field_type = block_access_kind_exn ~prim kind in
    ( None,
      env,
      To_jsir_result.add_instr_exn res
        (Set_field (x, Target_ocaml_int.to_int field, field_type, y)) )
  | Array_load (kind, load_kind, _mut) -> (
    match To_jsir_target.unboxed_array_kind kind with
    | Some _ ->
      let kind = unboxed_array_access_kind_exn ~prim kind (Load load_kind) in
      use_prim_with_int' (Jsir.Unboxed_array.prim kind Get)
    | None -> (
      match kind, load_kind with
      | (Naked_vec128s | Naked_vec256s | Naked_vec512s), _
      | _, (Naked_vec128s | Naked_vec256s | Naked_vec512s) ->
        (* No SIMD *)
        primitive_not_supported prim
      | Naked_floats, Naked_floats ->
        use_prim_with_int' (Extern ("caml_floatarray_unsafe_get", None))
      | ( Naked_floats,
          ( Immediates | Gc_ignorable_values | Values | Naked_float32s
          | Naked_ints | Naked_int8s | Naked_int16s | Naked_int32s
          | Naked_int64s | Naked_nativeints | Naked_masks ) ) ->
        Misc.fatal_errorf "Array_load: cannot load %a from a float array"
          Flambda_primitive.Array_load_kind.print load_kind
      | ( ( Immediates | Gc_ignorable_values | Values | Naked_float32s
          | Naked_ints | Naked_int8s | Naked_int16s | Naked_int32s
          | Naked_int64s | Naked_nativeints | Naked_masks | Unboxed_product _ ),
          ( Immediates | Gc_ignorable_values | Values | Naked_floats
          | Naked_float32s | Naked_ints | Naked_int8s | Naked_int16s
          | Naked_int32s | Naked_int64s | Naked_nativeints | Naked_masks ) ) ->
        use_prim_with_int' Array_get))
  | String_or_bigstring_load (value, width) -> (
    (* Flambda inserts the bounds checks itself, so these loads can always use
       the unchecked primitives. *)
    let byte_load : Jsir.prim =
      match value with
      | String -> Extern ("caml_string_unsafe_get", None)
      | Bytes -> Extern ("caml_bytes_unsafe_get", None)
      | Bigstring -> Extern ("caml_ba_get_raw_unsafe", Some bigstring_hint)
    in
    let wide_load access = unsafe_string_like_access value access in
    let load ~env ~res prim =
      let x, res = prim_arg ~env ~res x in
      let y, env, res = string_like_index ~env ~res y in
      use_prim0 ~env ~res prim [x; y]
    in
    let load_and_sign_extend ~bits prim =
      let var, env, res = load ~env ~res prim in
      sign_extend ~env ~res ~bits (Pv var)
    in
    let load prim =
      let var, env, res = load ~env ~res prim in
      Some var, env, res
    in
    match width with
    | Eight -> load byte_load
    | Eight_signed -> load_and_sign_extend ~bits:8 byte_load
    | Sixteen -> load (wide_load Get16)
    | Sixteen_signed -> load_and_sign_extend ~bits:16 (wide_load Get16)
    | Thirty_two -> load (wide_load Get32)
    | Single -> load (wide_load Getf32)
    | Sixty_four -> load (wide_load Get64)
    | One_twenty_eight _ | Two_fifty_six _ | Five_twelve _ | Mask ->
      primitive_not_supported prim)
  | Bigarray_load (_dims, kind, layout) ->
    (* The index calculation is already done in Flambda, so the raw accessor
       only needs the resulting offset. *)
    use_prim'
      (Extern ("caml_ba_get_raw_unsafe", Some (bigarray_hint ~kind ~layout)))
  | Phys_equal Eq -> use_prim' Eq
  | Phys_equal Neq -> use_prim' Neq
  | Int_arith (kind, op) -> (
    let op_name =
      match op with
      | Add -> "add"
      | Sub -> "sub"
      | Mul -> "mul"
      | Div Signed -> "div"
      | Div Unsigned -> "unsigned_div"
      | Mod Signed -> "mod"
      | Mod Unsigned -> "unsigned_mod"
      | And -> "and"
      | Or -> "or"
      | Xor -> "xor"
    in
    let percent_for_imms =
      (* The unsigned operations are runtime functions, as in bytecode *)
      match op with
      | Div Unsigned | Mod Unsigned -> false
      | Add | Sub | Mul | Div Signed | Mod Signed | And | Or | Xor -> true
    in
    let prim : Jsir.prim =
      Extern (with_int_prefix ~kind op_name ~percent_for_imms, None)
    in
    match smallint_bits kind, op with
    | None, _ when tagged_as_int kind && percent_for_imms ->
      let x, env, res = untagged_arg ~env ~res x in
      let y, env, res = untagged_arg ~env ~res y in
      let var, env, res = use_prim0 ~env ~res prim [x; y] in
      tag_int_result ~env ~res var
    | None, _ | Some _, (And | Or | Xor | Mod Signed) ->
      (* Bitwise operations on sign-extended operands yield sign-extended
         results, and a signed remainder is always smaller in magnitude than the
         divisor, so it is in range too. *)
      use_prim' prim
    | Some bits, (Add | Sub | Mul | Div Signed) ->
      (* The result may be out of range, e.g. [-128 / -1] for [int8] *)
      let var, env, res = use_prim0' ~env ~res prim [x; y] in
      sign_extend ~env ~res ~bits (Pv var)
    | Some bits, (Div Unsigned | Mod Unsigned) ->
      (* Zero-extend the operands to get their unsigned values *)
      let x, res = prim_arg ~env ~res x in
      let y, res = prim_arg ~env ~res y in
      let x, env, res = zero_extend ~env ~res ~bits x in
      let y, env, res = zero_extend ~env ~res ~bits y in
      let var, env, res = use_prim0 ~env ~res prim [Pv x; Pv y] in
      sign_extend ~env ~res ~bits (Pv var))
  | Int_shift (kind, op) -> (
    let op_name =
      match kind, op with
      | (Tagged_immediate | Naked_immediate | Naked_int8 | Naked_int16), Lsl ->
        "lsl"
      | (Naked_int32 | Naked_int64 | Naked_nativeint), Lsl -> "shift_left"
      | (Tagged_immediate | Naked_immediate | Naked_int8 | Naked_int16), Lsr ->
        "lsr"
      | (Naked_int32 | Naked_int64 | Naked_nativeint), Lsr ->
        "shift_right_unsigned"
      | (Tagged_immediate | Naked_immediate | Naked_int8 | Naked_int16), Asr ->
        "asr"
      | (Naked_int32 | Naked_int64 | Naked_nativeint), Asr -> "shift_right"
    in
    let prim : Jsir.prim =
      Extern (with_int_prefix ~kind op_name ~percent_for_imms:true, None)
    in
    match smallint_bits kind, op with
    | None, _ when tagged_as_int kind ->
      let x, env, res = untagged_arg ~env ~res x in
      let y, res = prim_arg ~env ~res y in
      let var, env, res = use_prim0 ~env ~res prim [x; y] in
      tag_int_result ~env ~res var
    | None, _ | Some _, Asr -> use_prim' prim
    | Some bits, Lsl ->
      let var, env, res = use_prim0' ~env ~res prim [x; y] in
      sign_extend ~env ~res ~bits (Pv var)
    | Some bits, Lsr ->
      (* Shift the unsigned value, then sign-extend (e.g. for a shift by 0) *)
      let x, res = prim_arg ~env ~res x in
      let y, res = prim_arg ~env ~res y in
      let x, env, res = zero_extend ~env ~res ~bits x in
      let var, env, res = use_prim0 ~env ~res prim [Pv x; y] in
      sign_extend ~env ~res ~bits (Pv var))
  | Int_comp (kind, behaviour) -> (
    match behaviour with
    | Yielding_bool comparison -> (
      let boxed (boxed : Optimization_hint.boxed_integer) =
        (* wasm_of_ocaml compiles the [Eq], [Lt]... primitives as comparisons of
           ints, and these runtime primitives as comparisons of the integers
           given by the hint. *)
        let hint : Optimization_hint.ccall option = Some (Hint_int boxed) in
        ( Jsir.Extern ("caml_equal", hint),
          Jsir.Extern ("caml_notequal", hint),
          Jsir.Extern ("caml_lessthan", hint),
          Jsir.Extern ("caml_lessequal", hint) )
      in
      let eq, neq, lt, le =
        match kind, Clflags.jsir_target_exn () with
        | (Tagged_immediate | Naked_immediate | Naked_int8 | Naked_int16), _
        | (Naked_int32 | Naked_nativeint), Js ->
          (* Sign extension preserves both signed and unsigned ordering, so
             smallints can be compared directly. 32-bit integers are plain JS
             numbers, so they don't need any hints either. *)
          Jsir.Eq, Jsir.Neq, Jsir.Lt, Jsir.Le
        | Naked_int32, Wasm -> boxed Int32
        | Naked_nativeint, Wasm -> boxed Nativeint
        | Naked_int64, _ -> boxed Int64
      in
      let x, y, env, res =
        match kind, comparison with
        | Tagged_immediate, (Lt _ | Gt _ | Le _ | Ge _) ->
          let x, env, res = untagged_arg ~env ~res x in
          let y, env, res = untagged_arg ~env ~res y in
          x, y, env, res
        | Tagged_immediate, (Eq | Neq)
        | ( ( Naked_immediate | Naked_int8 | Naked_int16 | Naked_int32
            | Naked_int64 | Naked_nativeint ),
            _ ) ->
          (* Values are compared for equality as they are. *)
          let x, res = prim_arg ~env ~res x in
          let y, res = prim_arg ~env ~res y in
          x, y, env, res
      in
      (* Unsigned comparisons: ints have the [Ult] primitive, and the other
         kinds get their sign bits flipped and are compared as signed. *)
      let unsigned_lt x y =
        match kind with
        | Tagged_immediate | Naked_immediate | Naked_int8 | Naked_int16 ->
          use_prim ~env ~res Ult [x; y]
        | Naked_int32 | Naked_int64 | Naked_nativeint ->
          let x, env, res = flip_sign_bit ~env ~res ~kind x in
          let y, env, res = flip_sign_bit ~env ~res ~kind y in
          use_prim ~env ~res lt [Pv x; Pv y]
      in
      let unsigned_le x y =
        match kind with
        | Tagged_immediate | Naked_immediate | Naked_int8 | Naked_int16 ->
          let var_ult, env, res = use_prim0 ~env ~res Ult [x; y] in
          let var_eq, env, res = use_prim0 ~env ~res eq [x; y] in
          use_prim ~env ~res (Extern ("%int_or", None)) [Pv var_ult; Pv var_eq]
        | Naked_int32 | Naked_int64 | Naked_nativeint ->
          let x, env, res = flip_sign_bit ~env ~res ~kind x in
          let y, env, res = flip_sign_bit ~env ~res ~kind y in
          use_prim ~env ~res le [Pv x; Pv y]
      in
      match comparison with
      | Eq -> use_prim ~env ~res eq [x; y]
      | Neq -> use_prim ~env ~res neq [x; y]
      | Lt Signed -> use_prim ~env ~res lt [x; y]
      | Lt Unsigned -> unsigned_lt x y
      | Gt Signed -> use_prim ~env ~res lt [y; x]
      | Gt Unsigned -> unsigned_lt y x
      | Le Signed -> use_prim ~env ~res le [x; y]
      | Le Unsigned -> unsigned_le x y
      | Ge Signed -> use_prim ~env ~res le [y; x]
      | Ge Unsigned -> unsigned_le y x)
    | Yielding_int_like_compare_functions signed_or_unsigned -> (
      let compare : Jsir.prim =
        Extern (with_int_prefix ~kind "compare" ~percent_for_imms:false, None)
      in
      match signed_or_unsigned with
      | Signed -> use_prim' compare
      | Unsigned ->
        (* Map the operands to values whose signed ordering is the unsigned
           ordering of the originals. Smallints should be zero-extended, and the
           sign bit of the other kinds should be flipped. *)
        let to_signed_order =
          match kind with
          | Naked_int8 -> zero_extend ~bits:8
          | Naked_int16 -> zero_extend ~bits:16
          | Tagged_immediate | Naked_immediate | Naked_int32 | Naked_int64
          | Naked_nativeint ->
            flip_sign_bit ~kind
        in
        let x, res = prim_arg ~env ~res x in
        let y, res = prim_arg ~env ~res y in
        let x, env, res = to_signed_order ~env ~res x in
        let y, env, res = to_signed_order ~env ~res y in
        use_prim ~env ~res compare [Pv x; Pv y]))
  | Float_arith (bitwidth, op) ->
    let op_name =
      match op with Add -> "add" | Sub -> "sub" | Mul -> "mul" | Div -> "div"
    in
    let extern_name = with_float_suffix ~bitwidth op_name in
    use_prim' (Extern (extern_name, None))
  | Float_comp (bitwidth, behaviour) ->
    let extern_name =
      match behaviour with
      | Yielding_bool comparison ->
        let op_name =
          match comparison with
          | Eq -> "eq"
          | Neq -> "neq"
          | Lt () -> "lt"
          | Gt () -> "gt"
          | Le () -> "le"
          | Ge () -> "ge"
        in
        with_float_suffix ~bitwidth op_name
      | Yielding_int_like_compare_functions () -> (
        match bitwidth with
        | Float64 -> "caml_float_compare"
        | Float32 -> "caml_float32_compare")
    in
    use_prim' (Extern (extern_name, None))
  | Atomic_load (offset_units, _) ->
    atomic_field ~env ~res offset_units "caml_atomic_load_field" ~base:x
      ~offset:y []
  | Bigarray_get_alignment _ ->
    (* Only used for SIMD *)
    primitive_not_supported prim
  | Poke _ ->
    (* Unsupported in bytecode *)
    primitive_not_supported prim
  | Read_offset (kind, _) -> read_offset ~env ~res ~kind ~base:x ~offset:y

let ternary_exn ~env ~res ~prim (f : Flambda_primitive.ternary_primitive) x y z
    =
  let use_prim' prim = use_prim' ~env ~res prim [x; y; z] in
  match f with
  | Array_set (kind, set_kind) -> (
    match To_jsir_target.unboxed_array_kind kind with
    | Some _ ->
      let kind = unboxed_array_access_kind_exn ~prim kind (Set set_kind) in
      let x, res = prim_arg ~env ~res x in
      let y, env, res = untagged_arg ~env ~res y in
      let z, res = prim_arg ~env ~res z in
      use_prim ~env ~res (Jsir.Unboxed_array.prim kind Set) [x; y; z]
    | None -> (
      match kind, set_kind with
      | (Naked_vec128s | Naked_vec256s | Naked_vec512s), _
      | _, (Naked_vec128s | Naked_vec256s | Naked_vec512s) ->
        (* No SIMD *)
        primitive_not_supported prim
      | Naked_floats, Naked_floats ->
        let x, res = prim_arg ~env ~res x in
        let y, env, res = untagged_arg ~env ~res y in
        let z, res = prim_arg ~env ~res z in
        use_prim ~env ~res
          (Extern ("caml_floatarray_unsafe_set", None))
          [x; y; z]
      | ( Naked_floats,
          ( Immediates | Gc_ignorable_values | Values _ | Naked_float32s
          | Naked_ints | Naked_int8s | Naked_int16s | Naked_int32s
          | Naked_int64s | Naked_nativeints | Naked_masks ) ) ->
        Misc.fatal_errorf "Array_set: cannot store %a into a flat float array"
          Flambda_primitive.Array_set_kind.print set_kind
      | ( ( Immediates | Gc_ignorable_values | Values | Naked_float32s
          | Naked_ints | Naked_int8s | Naked_int16s | Naked_int32s
          | Naked_int64s | Naked_nativeints | Naked_masks | Unboxed_product _ ),
          ( Immediates | Gc_ignorable_values | Values _ | Naked_floats
          | Naked_float32s | Naked_ints | Naked_int8s | Naked_int16s
          | Naked_int32s | Naked_int64s | Naked_nativeints | Naked_masks ) ) ->
        let arr, res =
          match prim_arg ~env ~res x with
          | Pv v, res -> v, res
          | Pc _, _res -> Misc.fatal_error "Array_set on constant"
        in
        let index, env, res =
          match untagged_arg ~env ~res y with
          | Pv index, env, res -> index, env, res
          | Pc _, env, _ ->
            let index, res = To_jsir_shared.simple ~env ~res y in
            index, env, res
        in
        let new_value, res = To_jsir_shared.simple ~env ~res z in
        ( None,
          env,
          To_jsir_result.add_instr_exn res (Array_set (arr, index, new_value)) )
      ))
  | Bytes_or_bigstring_set (value, width) ->
    (* As for [String_or_bigstring_load], these stores are always unsafe. *)
    let string_like_value : Flambda_primitive.string_like_value =
      match value with Bytes -> Bytes | Bigstring -> Bigstring
    in
    let wide_store access =
      unsafe_string_like_access string_like_value access
    in
    let prim : Jsir.prim =
      match value, width with
      | _, One_twenty_eight _ | _, Two_fifty_six _ | _, Five_twelve _ | _, Mask
        ->
        (* No SIMD *)
        primitive_not_supported prim
      | Bytes, (Eight | Eight_signed) -> Extern ("caml_bytes_unsafe_set", None)
      | Bigstring, (Eight | Eight_signed) ->
        Extern ("caml_ba_set_raw_unsafe", Some bigstring_hint)
      | _, (Sixteen | Sixteen_signed) -> wide_store Set16
      | _, Thirty_two -> wide_store Set32
      | _, Single -> wide_store Setf32
      | _, Sixty_four -> wide_store Set64
    in
    let x, res = prim_arg ~env ~res x in
    let y, env, res = string_like_index ~env ~res y in
    let z, res = prim_arg ~env ~res z in
    use_prim ~env ~res prim [x; y; z]
  | Bigarray_set (_dims, kind, layout) ->
    (* The index calculation is already done in Flambda, so the raw accessor
       only needs the resulting offset. *)
    use_prim'
      (Extern ("caml_ba_set_raw_unsafe", Some (bigarray_hint ~kind ~layout)))
  | Atomic_int_arith (offset_units, op) ->
    let extern_name =
      match op with
      | Fetch_add -> "caml_atomic_fetch_add_field"
      | Add -> "caml_atomic_add_field"
      | Sub -> "caml_atomic_sub_field"
      | And -> "caml_atomic_land_field"
      | Or -> "caml_atomic_lor_field"
      | Xor -> "caml_atomic_lxor_field"
    in
    atomic_field ~env ~res offset_units extern_name ~base:x ~offset:y [z]
  | Atomic_set (offset_units, _, _) ->
    let _var, env, res =
      atomic_field ~env ~res offset_units "caml_atomic_exchange_field" ~base:x
        ~offset:y [z]
    in
    unit ~env ~res
  | Atomic_exchange (offset_units, _, _) ->
    atomic_field ~env ~res offset_units "caml_atomic_exchange_field" ~base:x
      ~offset:y [z]
  | Write_offset (_, kind) -> write_offset ~env ~res ~kind ~base:x ~offset:y z

let quaternary_exn ~env ~res (f : Flambda_primitive.quaternary_primitive) w x y
    z =
  match f with
  | Atomic_compare_and_set (offset_units, _, _) ->
    atomic_field ~env ~res offset_units "caml_atomic_cas_field" ~base:w
      ~offset:x [y; z]
  | Atomic_compare_exchange { offset_units; _ } ->
    atomic_field ~env ~res offset_units "caml_atomic_compare_exchange_field"
      ~base:w ~offset:x [y; z]

let variadic_exn ~env ~res ~prim (f : Flambda_primitive.variadic_primitive) xs =
  match f with
  | Begin_region _ | Begin_try_region _ -> no_op ~env ~res
  | Make_block (kind, mut, _alloc_mode) ->
    let tag, block_type =
      match kind with
      | Values (tag, _with_subkind) -> Tag.Scannable.to_tag tag, None
      | Mixed (tag, shape) ->
        ( Tag.Scannable.to_tag tag,
          Option.map
            (fun shape -> Jsir.Mixed_block shape)
            (mixed_block_shape ~prim shape) )
      | Naked_floats -> Tag.double_array_tag, None
    in
    let expr, env, res =
      To_jsir_shared.block ?block_type ~env ~res ~tag ~mut ~fields:xs ()
    in
    let var = Jsir.Var.fresh () in
    Some var, env, To_jsir_result.add_instr_exn res (Let (var, expr))
  | Make_array (kind, mut, _mode) ->
    (* As in the bytecode path, every array other than a flat float array has
       tag 0. This is because the tags that native code gives arrays of unboxed
       numbers encode how they are packed, which doesn't apply here. *)
    let tag =
      match kind with
      | Immediates | Gc_ignorable_values | Values | Naked_ints | Naked_int8s
      | Naked_int16s | Naked_int32s | Naked_int64s | Naked_nativeints
      | Naked_masks | Naked_float32s | Unboxed_product _ ->
        0
      | Naked_floats -> Tag.double_array_tag |> Tag.to_int
      | Naked_vec128s | Naked_vec256s | Naked_vec512s ->
        (* No SIMD *)
        primitive_not_supported prim
    in
    let mutability : Jsir.mutability =
      match mut with
      | Mutable -> Maybe_mutable
      | Immutable | Immutable_unique -> Immutable
    in
    let block_type : Jsir.block_type =
      match To_jsir_target.unboxed_array_kind kind with
      | Some kind -> Unboxed_array kind
      | None -> Array
    in
    let xs, res = To_jsir_shared.simples ~env ~res xs in
    let var = Jsir.Var.fresh () in
    ( Some var,
      env,
      To_jsir_result.add_instr_exn res
        (Let (var, Block (tag, Array.of_list xs, block_type, mutability))) )

let primitive ~env ~res (prim : Flambda_primitive.t) =
  match prim with
  | Nullary f -> nullary_exn ~env ~res ~prim f
  | Unary (f, x) -> unary_exn ~env ~res ~prim f x
  | Binary (f, x, y) -> binary_exn ~env ~res ~prim f x y
  | Ternary (f, x, y, z) -> ternary_exn ~env ~res ~prim f x y z
  | Quaternary (f, w, x, y, z) -> quaternary_exn ~env ~res f w x y z
  | Variadic (f, xs) -> variadic_exn ~env ~res ~prim f xs

(* The externals which do not have the same results in WebAssembly as for
   bytecode programs, which share the runtime. *)
let extern_name name =
  match name with
  | "caml_alloc_dummy_mixed" when is_wasm () ->
    (* A mixed block is a struct. *)
    "caml_alloc_dummy_mixed_struct"
  | "caml_make_untagged_int_vect_bytecode" when is_wasm () ->
    (* An array of unboxed numbers has unboxed elements. *)
    "caml_make_untagged_int_array"
  | "caml_make_untagged_int8_vect_bytecode" when is_wasm () ->
    "caml_make_untagged_int8_array"
  | "caml_make_untagged_int16_vect_bytecode" when is_wasm () ->
    "caml_make_untagged_int16_array"
  | "caml_make_unboxed_int32_vect_bytecode" when is_wasm () ->
    "caml_make_unboxed_int32_array"
  | "caml_make_unboxed_int64_vect_bytecode" when is_wasm () ->
    "caml_make_unboxed_int64_array"
  | "caml_make_unboxed_nativeint_vect_bytecode" when is_wasm () ->
    "caml_make_unboxed_nativeint_array"
  | "caml_make_unboxed_float32_vect_bytecode" when is_wasm () ->
    "caml_make_unboxed_float32_array"
  | _ -> name

let extern ~env ~res symbol args =
  let args, res = prim_args ~env ~res args in
  let name = extern_name (Symbol.linkage_name_as_string symbol) in
  (* CR-someday selee: Bytecode attaches [Hint_primitive] to the calls of
     externals whose native name differs from the bytecode one, recording the
     name and the representations of the arguments and result. Flambda doesn't
     keep the native name so we don't emit the hint. This should eventually be
     threaded through. *)
  let var = Jsir.Var.fresh () in
  ( var,
    To_jsir_result.add_call_exn res
      (Let (var, Prim (Extern (name, None), args))) )

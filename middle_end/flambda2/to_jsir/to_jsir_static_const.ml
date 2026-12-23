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

let static_const_not_supported const =
  Misc.fatal_errorf "The static_const %a is not yet supported."
    Static_const.print const

let bind_expr_to_symbol ~env ~res symbol expr =
  (* The static group's symbols have already been added to the environment. *)
  let jvar, res = To_jsir_env.get_symbol_exn env ~res symbol in
  To_jsir_result.add_instr_exn res (Jsir.Let (jvar, expr))

let const_or_var ~env ~res ~symbol ~to_jsir_const ~number (x : 'a Or_variable.t)
    =
  match x with
  | Const c -> bind_expr_to_symbol ~env ~res symbol (Constant (to_jsir_const c))
  | Var (v, _dbg) ->
    let value_var, res = To_jsir_shared.var ~env ~res v in
    bind_expr_to_symbol ~env ~res symbol
      (Prim (Jsir.Number_conversion.prim (Box number), [Pv value_var]))

let block_shape const (shape : Flambda_kind.Scannable_block_shape.t) :
    Jsir.block_type * Jsir.field_type =
  match shape with
  | Value_only -> Plain_block, Non_float
  | Mixed_record shape -> (
    let unsupported () = static_const_not_supported const in
    match To_jsir_target.mixed_block_shape shape ~unsupported with
    | Some shape -> Mixed_block shape, Mixed shape
    | None -> Plain_block, Non_float)

let simple_block_or_array ~env ~res ~symbol ~tag ~mut
    ~(block_type : Jsir.block_type) fields =
  let fields = List.map Simple.With_debuginfo.simple fields in
  let all_consts = List.for_all Simple.is_const fields in
  let is_mixed =
    match block_type with
    | Mixed_block _ -> true
    | Array | Plain_block | Unknown | Unboxed_array _ -> false
  in
  if all_consts && (not (Mutability.is_mutable mut)) && not is_mixed
  then
    let values =
      ListLabels.map fields ~f:(fun x ->
          match Simple.must_be_const x with
          | Some const -> To_jsir_shared.reg_width_const const
          | None ->
            Misc.fatal_error
              "Found a non-constant in a Simple.t, even though we check that \
               all values are constants")
      |> Array.of_list
    in
    bind_expr_to_symbol ~env ~res symbol
      (Constant (Tuple (Tag.to_int tag, values, block_type)))
  else
    let expr, _env, res =
      To_jsir_shared.block ~block_type ~env ~res ~tag ~mut ~fields ()
    in
    bind_expr_to_symbol ~env ~res symbol expr

let numeric_block_or_array ?unboxed_array ~env ~res ~symbol values ~tag
    ~block_type ~to_bits ~bits_to_constant ~bits_to_array =
  let (block_type : Jsir.block_type), element_kind =
    match unboxed_array with
    | None -> block_type, None
    | Some kind -> (
      match To_jsir_target.unboxed_array kind with
      | Unboxed_array _ as block_type -> block_type, Some kind
      | (Array | Plain_block | Unknown | Mixed_block _) as block_type ->
        block_type, None)
  in
  let all_consts = List.for_all Or_variable.is_const values in
  if all_consts && Option.is_none element_kind
  then
    let f (x : 'a Or_variable.t) =
      match x with
      | Const c -> to_bits c
      | Var _ ->
        Misc.fatal_error
          "Found a variable in Or_variable.t, even though we check that all \
           values are constants"
    in
    let values = List.map f values |> Array.of_list in
    bind_expr_to_symbol ~env ~res symbol (Constant (bits_to_array values))
  else
    let values, res =
      List.fold_right
        (fun x (values, res) ->
          match (x : 'a Or_variable.t) with
          | Const c ->
            let var = Jsir.Var.fresh () in
            Option.iter (Jsir.Var.set_kind var) element_kind;
            ( var :: values,
              To_jsir_result.add_instr_exn res
                (Let (var, Constant (bits_to_constant (to_bits c)))) )
          | Var (v, _dbg) ->
            let var, res = To_jsir_shared.var ~env ~res v in
            var :: values, res)
        values ([], res)
    in
    let values = Array.of_list values in
    let expr : Jsir.expr = Block (tag, values, block_type, Immutable) in
    bind_expr_to_symbol ~env ~res symbol expr

let block_like ~env ~res symbol (const : Static_const.t) =
  match const with
  | Set_of_closures _closures ->
    Misc.fatal_errorf
      "Cannot translate %a: expected a block-like static const, instead found \
       Set_of_closures"
      Static_const.print const
  | Block (tag, mut, shape, fields) ->
    let tag = Tag.Scannable.to_tag tag in
    let block_type, _field_type = block_shape const shape in
    simple_block_or_array ~env ~res ~symbol ~tag ~mut ~block_type fields
  | Boxed_float32 value ->
    const_or_var ~env ~res ~symbol
      ~to_jsir_const:To_jsir_shared.float32_to_jsir_const ~number:Float32 value
  | Boxed_float value ->
    const_or_var ~env ~res ~symbol
      ~to_jsir_const:To_jsir_shared.float_to_jsir_const ~number:Float value
  | Boxed_int32 value ->
    const_or_var ~env ~res ~symbol
      ~to_jsir_const:To_jsir_shared.int32_to_jsir_const ~number:Int32 value
  | Boxed_int64 value ->
    const_or_var ~env ~res ~symbol
      ~to_jsir_const:To_jsir_shared.int64_to_jsir_const ~number:Int64 value
  | Boxed_nativeint value ->
    const_or_var ~env ~res ~symbol
      ~to_jsir_const:To_jsir_shared.nativeint_to_jsir_const ~number:Nativeint
      value
  | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _ ->
    (* Need SIMD *)
    static_const_not_supported const
  | Immutable_float_block values ->
    numeric_block_or_array ~env ~res ~symbol values
      ~tag:(Tag.to_int Tag.double_array_tag)
      ~block_type:Plain_block
      ~to_bits:Numeric_types.Float_by_bit_pattern.to_bits
      ~bits_to_constant:(fun bits -> Float bits)
      ~bits_to_array:(fun bits -> Float_array bits)
  | Immutable_float_array values ->
    numeric_block_or_array ~env ~res ~symbol values
      ~tag:(Tag.to_int Tag.double_array_tag)
      ~block_type:Array ~to_bits:Numeric_types.Float_by_bit_pattern.to_bits
      ~bits_to_constant:(fun bits -> Float bits)
      ~bits_to_array:(fun bits -> Float_array bits)
  | Immutable_float32_array values ->
    let tag =
      Cmm_helpers.Unboxed_or_untagged_array_tags.unboxed_float32_array_tag
        (List.length values)
    in
    numeric_block_or_array ~unboxed_array:Naked_float32 ~env ~res ~symbol values
      ~tag ~block_type:Array ~to_bits:Fun.id
      ~bits_to_constant:To_jsir_shared.float32_to_jsir_const
      ~bits_to_array:(fun bits ->
        Tuple (tag, Array.map To_jsir_shared.float32_to_jsir_const bits, Array))
  | Immutable_value_array values ->
    simple_block_or_array ~env ~res ~symbol ~tag:Tag.zero ~mut:Immutable
      ~block_type:Array values
  | Immutable_int_array values ->
    let tag =
      Cmm_helpers.Unboxed_or_untagged_array_tags.untagged_int_array_tag
    in
    numeric_block_or_array ~unboxed_array:Naked_immediate ~env ~res ~symbol
      values ~tag ~block_type:Array ~to_bits:Fun.id
      ~bits_to_constant:To_jsir_shared.target_ocaml_int_to_jsir_const
      ~bits_to_array:(fun bits ->
        Tuple
          ( tag,
            Array.map To_jsir_shared.target_ocaml_int_to_jsir_const bits,
            Array ))
  | Immutable_int8_array values ->
    let tag =
      Cmm_helpers.Unboxed_or_untagged_array_tags.untagged_int8_array_tag
        (List.length values)
    in
    numeric_block_or_array ~unboxed_array:Naked_int8 ~env ~res ~symbol values
      ~tag ~block_type:Array ~to_bits:Fun.id
      ~bits_to_constant:To_jsir_shared.int8_to_jsir_const
      ~bits_to_array:(fun bits ->
        Tuple (tag, Array.map To_jsir_shared.int8_to_jsir_const bits, Array))
  | Immutable_int16_array values ->
    let tag =
      Cmm_helpers.Unboxed_or_untagged_array_tags.untagged_int16_array_tag
        (List.length values)
    in
    numeric_block_or_array ~unboxed_array:Naked_int16 ~env ~res ~symbol values
      ~tag ~block_type:Array ~to_bits:Fun.id
      ~bits_to_constant:To_jsir_shared.int16_to_jsir_const
      ~bits_to_array:(fun bits ->
        Tuple (tag, Array.map To_jsir_shared.int16_to_jsir_const bits, Array))
  | Immutable_int32_array values ->
    let tag =
      Cmm_helpers.Unboxed_or_untagged_array_tags.unboxed_int32_array_tag
        (List.length values)
    in
    numeric_block_or_array ~unboxed_array:Naked_int32 ~env ~res ~symbol values
      ~tag ~block_type:Array ~to_bits:Fun.id
      ~bits_to_constant:To_jsir_shared.int32_to_jsir_const
      ~bits_to_array:(fun bits ->
        Tuple (tag, Array.map To_jsir_shared.int32_to_jsir_const bits, Array))
  | Immutable_int64_array values ->
    let tag =
      Cmm_helpers.Unboxed_or_untagged_array_tags.unboxed_int64_array_tag
    in
    numeric_block_or_array ~unboxed_array:Naked_int64 ~env ~res ~symbol values
      ~tag ~block_type:Array ~to_bits:Fun.id
      ~bits_to_constant:To_jsir_shared.int64_to_jsir_const
      ~bits_to_array:(fun bits ->
        Tuple (tag, Array.map To_jsir_shared.int64_to_jsir_const bits, Array))
  | Immutable_nativeint_array values ->
    let tag =
      Cmm_helpers.Unboxed_or_untagged_array_tags.unboxed_nativeint_array_tag
    in
    numeric_block_or_array ~unboxed_array:Naked_nativeint ~env ~res ~symbol
      values ~tag ~block_type:Array ~to_bits:Fun.id
      ~bits_to_constant:To_jsir_shared.nativeint_to_jsir_const
      ~bits_to_array:(fun bits ->
        Tuple (tag, Array.map To_jsir_shared.nativeint_to_jsir_const bits, Array))
  | Immutable_vec128_array _ | Immutable_vec256_array _
  | Immutable_vec512_array _ | Immutable_mask_array _ ->
    (* Need SIMD *)
    static_const_not_supported const
  | Empty_array kind -> (
    let unboxed_array : Jsir.block_type option =
      let unboxed_array kind = Some (To_jsir_target.unboxed_array kind) in
      match kind with
      | Naked_float32s -> unboxed_array Naked_float32
      | Naked_ints -> unboxed_array Naked_immediate
      | Naked_int8s -> unboxed_array Naked_int8
      | Naked_int16s -> unboxed_array Naked_int16
      | Naked_int32s -> unboxed_array Naked_int32
      | Naked_int64s -> unboxed_array Naked_int64
      | Naked_nativeints -> unboxed_array Naked_nativeint
      | Values_or_immediates_or_naked_floats | Unboxed_products | Naked_vec128s
      | Naked_vec256s | Naked_vec512s | Naked_masks ->
        None
    in
    match unboxed_array with
    | Some (Unboxed_array _ as block_type) ->
      (* In WebAssembly, the elements of an array of unboxed numbers are stored
         unboxed. *)
      bind_expr_to_symbol ~env ~res symbol
        (Block (0, [||], block_type, Immutable))
    | Some (Array | Plain_block | Unknown | Mixed_block _) | None ->
      (* [Empty_array] takes in the kind because native code has different
         representation for arrays of unboxed numbers such as int32 and int64;
         however, in JavaScript, they are uniformly represented as JavaScript
         arrays, and so the kind can safely be ignored.

         CR-someday selee: Technically the tag should differ based on the array
         type, but there is no way to differentiate between a normal array and a
         float array anyway (in [Empty_array_kind.t]) and so even [ocamlopt]
         doesn't put the float array tag; moreover, our implementation here is
         also the behaviour of upstream JSOO. This therefore doesn't seem
         important enough to warrant a new JSOO primitive taking in a tag, but
         maybe it's still worth fixing in the future just for uniformity. *)
      bind_expr_to_symbol ~env ~res symbol
        (Prim
           ( Extern ("caml_array_make", None),
             [Pc (Int Targetint.zero); Pc Null_] )))
  | Immutable_string value ->
    bind_expr_to_symbol ~env ~res symbol (Constant (String value))

let cyclic_block_fields symbol (const : Static_const.t) =
  match const with
  | Block (tag, _mut, shape, fields) ->
    let block_type, field_type = block_shape const shape in
    ( Tag.to_int (Tag.Scannable.to_tag tag),
      block_type,
      field_type,
      List.map Simple.With_debuginfo.simple fields )
  | Immutable_value_array fields ->
    ( Tag.to_int Tag.zero,
      (Array : Jsir.block_type),
      (Non_float : Jsir.field_type),
      List.map Simple.With_debuginfo.simple fields )
  | Set_of_closures _ ->
    Misc.fatal_errorf "Expected a block-like static constant for %a"
      Symbol.print symbol
  | Boxed_float32 _ | Boxed_float _ | Boxed_int32 _ | Boxed_int64 _
  | Boxed_nativeint _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Immutable_float_block _ | Immutable_float_array _
  | Immutable_float32_array _ | Immutable_int_array _ | Immutable_int8_array _
  | Immutable_int16_array _ | Immutable_int32_array _ | Immutable_int64_array _
  | Immutable_nativeint_array _ | Immutable_vec128_array _
  | Immutable_vec256_array _ | Immutable_vec512_array _ | Immutable_mask_array _
  | Empty_array _ | Immutable_string _ ->
    Misc.fatal_errorf
      "The static constant %a bound to %a cannot refer to other symbols, so \
       should not be part of a cycle of static definitions"
      Static_const.print const Symbol.print symbol

let is_deferred ~symbols_in_cycle field =
  Simple.pattern_match' field
    ~const:(fun _ -> false)
    ~var:(fun _ ~coercion:_ -> false)
    ~symbol:(fun symbol ~coercion:_ -> Symbol.Set.mem symbol symbols_in_cycle)

let preallocate_block_like ~env ~res ~symbols_in_cycle symbol const =
  let tag, block_type, _field_type, fields = cyclic_block_fields symbol const in
  (* A deferred field is a symbol, so it is a value field. *)
  let placeholder = Jsir.Var.fresh () in
  let res =
    To_jsir_result.add_instr_exn res
      (Let (placeholder, Constant (Int Targetint.zero)))
  in
  (* Deferred fields will be set by [initialise_block_like]. *)
  let fields, res =
    List.fold_right
      (fun field (fields, res) ->
        if is_deferred ~symbols_in_cycle field
        then placeholder :: fields, res
        else
          let var, res = To_jsir_shared.simple ~env ~res field in
          var :: fields, res)
      fields ([], res)
  in
  let jvar, res = To_jsir_env.get_symbol_exn env ~res symbol in
  (* The block is mutated by [initialise_block_like], and so cannot be
     [Immutable]. *)
  To_jsir_result.add_instr_exn res
    (Let (jvar, Block (tag, Array.of_list fields, block_type, Maybe_mutable)))

let initialise_block_like ~env ~res ~symbols_in_cycle symbol const =
  let _tag, _block_type, field_type, fields =
    cyclic_block_fields symbol const
  in
  let jvar, res = To_jsir_env.get_symbol_exn env ~res symbol in
  let _index, res =
    let set_field res index field =
      if is_deferred ~symbols_in_cycle field
      then
        let var, res = To_jsir_shared.simple ~env ~res field in
        To_jsir_result.add_instr_exn res
          (Set_field (jvar, index, field_type, var))
      else res
    in
    List.fold_left
      (fun (index, res) field -> index + 1, set_field res index field)
      (0, res) fields
  in
  res

let prepare_code ~env ~res ~code_id code =
  let params_and_body = Code0.params_and_body code in
  Flambda.Function_params_and_body.pattern_match params_and_body
    ~f:(fun
        ~return_continuation:_
        ~exn_continuation:_
        bound_params
        ~body:_
        ~my_closure:_
        ~is_my_closure_used:_
        ~my_alloc_mode:_
        ~my_depth:_
        ~free_names_of_body:_
      ->
      let params =
        List.init (Bound_parameters.cardinal bound_params) (fun _ ->
            Jsir.Var.fresh ())
        |> To_jsir_target.with_void_placeholders (Code0.params_arity code)
             ~placeholder:Jsir.Var.fresh
      in
      let res, addr = To_jsir_result.reserve_address res in
      let closure = Jsir.Var.fresh () in
      let free_names = Code0.free_names code in
      (* Code that does not use [my_closure] or project from any closure can
         share a single closure, bound by [code_closure]. This also provides a
         binding when the reaper unboxes a closure and deletes its
         [Set_of_closures]. *)
      let closure_bound_with_code =
        (not (Code0.is_my_closure_used code))
        && Function_slot.Set.is_empty
             (Name_occurrences.function_slots_in_normal_projections free_names)
        && Value_slot.Set.is_empty
             (Name_occurrences.value_slots_in_normal_projections free_names)
      in
      let hint = To_jsir_shared.closure_hint (Code0.code_metadata code) in
      (* As for bytecode, the location of a closure is the end of its
         function. *)
      let loc =
        To_jsir_result.parse_info_of_debuginfo (Code0.dbg code) ~pos:`End
      in
      let env =
        To_jsir_env.add_code_id env code_id ~addr ~params ~closure
          ~closure_bound_with_code ~hint ~loc
      in
      let function_slots =
        Name_occurrences.all_function_slots_at_normal_mode free_names
      in
      let value_slots =
        Name_occurrences.all_value_slots_at_normal_mode free_names
      in
      (* We create new variables that represent each function and value slots,
         if they don't exist already, and use them everywhere that the
         corresponding slot is used. We will make sure later (when translating
         [Set_of_closures]) that the closures or values representing these slots
         are bound to the correct variables. *)
      let env =
        Function_slot.Set.fold
          (fun slot env -> To_jsir_env.add_function_slot_if_not_found env slot)
          function_slots env
      in
      let env =
        Value_slot.Set.fold
          (fun slot env -> To_jsir_env.add_value_slot_if_not_found env slot)
          value_slots env
      in
      env, res)

let code_closure ~env ~res code_id =
  let ({ addr; params; closure; closure_bound_with_code; hint; loc }
        : To_jsir_env.code_id) =
    To_jsir_env.get_code_id_exn env code_id
  in
  if closure_bound_with_code
  then
    To_jsir_result.add_instr_exn res
      (Let (closure, Closure (params, (addr, []), (hint, loc))))
  else res

let code ~env ~res ~translate_body ~code_id code =
  let params_and_body = Code0.params_and_body code in
  Flambda.Function_params_and_body.pattern_match params_and_body
    ~f:(fun
        ~return_continuation
        ~exn_continuation
        bound_params
        ~body
        ~my_closure
        ~is_my_closure_used:_
        ~my_alloc_mode:_
        ~my_depth:_
        ~free_names_of_body:_
      ->
      (* All code in this static group has already been prepared. *)
      let ({ addr;
             params = params_jvar;
             closure;
             closure_bound_with_code = _;
             hint = _;
             loc = _
           }
            : To_jsir_env.code_id) =
        To_jsir_env.get_code_id_exn env code_id
      in
      let res = To_jsir_result.new_block_with_addr_exn res ~addr ~params:[] in
      let res = To_jsir_result.add_event_exn res (Code0.dbg code) ~pos:`Start in
      let params_fvar =
        Bound_parameters.to_list bound_params
        |> List.map (fun param -> Some (Bound_parameter.var param))
        |> To_jsir_target.with_void_placeholders (Code0.params_arity code)
             ~placeholder:(fun () -> None)
      in
      let env_with_params =
        List.fold_left2
          (fun env param_fvar param_jvar ->
            match param_fvar with
            | Some param_fvar -> To_jsir_env.add_var env param_fvar param_jvar
            | None -> env)
          env params_fvar params_jvar
      in
      let env_with_params =
        To_jsir_env.set_my_closure env_with_params my_closure closure
      in
      let _env_with_params, res =
        (* Throw away the environment after translating the body *)
        translate_body
          ~env:
            (To_jsir_env.enter_function_body env_with_params
               ~return_continuation ~exn_continuation)
          ~res body
      in
      env, res)

let name_code code_id code_var =
  if Flambda_features.debug ()
  then
    let name = Code_id.name code_id in
    if not (String.equal name "fn" || String.starts_with ~prefix:"fn[" name)
    then Jsir.Var.set_name code_var name

let define_explicit_code ~res code_id code =
  let res, (jsir_code : To_jsir_result.code) =
    match To_jsir_result.find_code res code_id with
    | Some jsir_code -> res, jsir_code
    | None -> To_jsir_env.declare_code ~res code_id (Code0.code_metadata code)
  in
  let res = To_jsir_result.define_code_exn res code_id in
  name_code code_id jsir_code.code_var;
  res, jsir_code

let explicit_code_params ~env ~code_id ~arity ~params_arity bound_params
    ~my_closure ~is_my_closure_used =
  let params, env_with_params =
    To_jsir_shared.bound_parameters ~env bound_params
  in
  let params =
    To_jsir_target.with_void_placeholders params_arity params
      ~placeholder:(fun () ->
        let var = Jsir.Var.fresh () in
        Jsir.Var.set_kind var To_jsir_target.void_placeholder_kind;
        var)
  in
  if List.compare_length_with params arity <> 0
  then
    Misc.fatal_errorf "The code %a has %d parameters, but its arity is %d"
      Code_id.print code_id (List.length params) arity;
  let closure = Jsir.Var.fresh () in
  (* Leave [my_closure] unbound when unused so any accidental reference fails
     during translation; direct calls omit the closure in that case (see
     [To_jsir.closure_of_direct_call]). *)
  let env_with_params =
    if is_my_closure_used
    then To_jsir_env.set_my_closure env_with_params my_closure closure
    else env_with_params
  in
  params, closure, env_with_params

let start_explicit_code_body ~res ~code_id code ~code_var ~loc ~params ~closure
    =
  let hint = To_jsir_shared.closure_hint (Code0.code_metadata code) in
  let res, addr = To_jsir_result.reserve_address res in
  let param_kinds, result_kind =
    To_jsir_target.code_kinds (Code0.code_metadata code)
  in
  Jsir.Var.set_kind closure Value;
  let expr : Jsir.expr =
    Code
      { params = params @ [closure];
        cont = addr, [];
        hint;
        loc;
        export = To_jsir_result.code_export res code_id;
        param_kinds;
        result_kind
      }
  in
  let res = To_jsir_result.add_instr_exn res (Let (code_var, expr)) in
  let res = To_jsir_result.new_block_with_addr_exn res ~addr ~params:[] in
  To_jsir_result.add_event_exn res (Code0.dbg code) ~pos:`Start

let explicit_code ~env ~res ~translate_body ~code_id code =
  let params_and_body = Code0.params_and_body code in
  Flambda.Function_params_and_body.pattern_match params_and_body
    ~f:(fun
        ~return_continuation
        ~exn_continuation
        bound_params
        ~body
        ~my_closure
        ~is_my_closure_used:_
        ~my_alloc_mode:_
        ~my_depth:_
        ~free_names_of_body:_
      ->
      let res, ({ code_var; arity; loc } : To_jsir_result.code) =
        define_explicit_code ~res code_id code
      in
      let params, closure, env_with_params =
        explicit_code_params ~env ~code_id ~arity
          ~params_arity:(Code0.params_arity code) bound_params ~my_closure
          ~is_my_closure_used:(Code0.is_my_closure_used code)
      in
      let res =
        start_explicit_code_body ~res ~code_id code ~code_var ~loc ~params
          ~closure
      in
      let env_with_params =
        To_jsir_env.enter_function_body env_with_params ~return_continuation
          ~exn_continuation
      in
      let _env_with_params, res =
        (* Throw away the environment after translating the body *)
        translate_body ~env:env_with_params ~res body
      in
      res)

(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                        Guillaume Bury, OCamlPro                        *)
(*                                                                        *)
(*   Copyright 2019--2019 OCamlPro SAS                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open! Cmm_helpers
open! Cmm_builtins
module Ece = Effects_and_coeffects

let remove_skipped_params params_with_types =
  List.filter_map
    (fun (v, param_type) ->
      match (param_type : Cmm.machtype To_cmm_env.param_type) with
      | Skip_param -> None
      | Param machtype -> Some (v, machtype))
    params_with_types

let rec remove_skipped_args args param_types =
  match args, (param_types : _ To_cmm_env.param_type list) with
  | [], [] -> []
  | _ :: r, Skip_param :: r' -> remove_skipped_args r r'
  | arg :: r, Param _ :: r' -> arg :: remove_skipped_args r r'
  | _ :: _, [] | [], _ :: _ ->
    Misc.fatal_errorf
      "Mismatched list sizes in To_cmm_shared.remove_skipped_args"

let remove_var_with_provenance free_vars var =
  let v = Backend_var.With_provenance.var var in
  Backend_var.Set.remove v free_vars

let remove_var_opt_with_provenance free_vars var =
  match var with
  | None -> free_vars
  | Some var -> remove_var_with_provenance free_vars var

let remove_vars_with_machtype free_vars vars =
  List.fold_left
    (fun free_vars (cmm_var, _machtype) ->
      remove_var_with_provenance free_vars cmm_var)
    free_vars vars

let exttype_of_kind (k : Flambda_kind.t) : Cmm.exttype =
  match k with
  | Value -> XInt
  | Naked_number Naked_float -> XFloat
  | Naked_number Naked_float32 -> XFloat32
  | Naked_number Naked_int64 -> XInt64
  | Naked_number Naked_int32 -> XInt32
  | Naked_number Naked_int16 -> XInt16
  | Naked_number Naked_int8 -> XInt8
  | Naked_number (Naked_immediate | Naked_nativeint) -> XInt64
  | Naked_number Naked_vec128 -> XVec128
  | Naked_number Naked_vec256 -> XVec256
  | Naked_number Naked_vec512 -> XVec512
  | Naked_number Naked_mask -> XMask
  | Region -> Misc.fatal_error "[Region] kind not expected here"
  | Rec_info -> Misc.fatal_error "[Rec_info] kind not expected here"

let machtype_of_kind (kind : Flambda_kind.With_subkind.t) =
  match Flambda_kind.With_subkind.kind kind with
  | Value ->
    if Flambda_kind.With_subkind.is_immediate_or_null kind
    then Cmm.typ_int
    else Cmm.typ_val
  | Naked_number Naked_float -> Cmm.typ_float
  | Naked_number Naked_float32 -> Cmm.typ_float32
  | Naked_number Naked_vec128 -> Cmm.typ_vec128
  | Naked_number Naked_vec256 -> Cmm.typ_vec256
  | Naked_number Naked_vec512 -> Cmm.typ_vec512
  | Naked_number Naked_mask -> Cmm.typ_mask
  | Naked_number
      ( Naked_immediate | Naked_int8 | Naked_int16 | Naked_int32 | Naked_int64
      | Naked_nativeint ) ->
    Cmm.typ_int
  | Region -> Cmm.typ_int
  | Rec_info -> Misc.fatal_error "[Rec_info] kind not expected here"

let extended_machtype_of_kind (kind : Flambda_kind.With_subkind.t) =
  match Flambda_kind.With_subkind.kind kind with
  | Value ->
    if Flambda_kind.With_subkind.is_immediate_or_null kind
    then Extended_machtype.typ_tagged_int
    else Extended_machtype.typ_val
  | Naked_number Naked_float -> Extended_machtype.typ_float
  | Naked_number Naked_float32 -> Extended_machtype.typ_float32
  | Naked_number Naked_vec128 -> Extended_machtype.typ_vec128
  | Naked_number Naked_vec256 -> Extended_machtype.typ_vec256
  | Naked_number Naked_vec512 -> Extended_machtype.typ_vec512
  | Naked_number Naked_mask -> Extended_machtype.typ_mask
  | Naked_number
      ( Naked_immediate | Naked_int8 | Naked_int16 | Naked_int32 | Naked_int64
      | Naked_nativeint ) ->
    Extended_machtype.typ_any_int
  | Region -> Misc.fatal_error "[Region] kind not expected here"
  | Rec_info -> Misc.fatal_error "[Rec_info] kind not expected here"

let memory_chunk_of_kind (kind : Flambda_kind.With_subkind.t) : Cmm.memory_chunk
    =
  match Flambda_kind.With_subkind.kind kind with
  | Value ->
    if Flambda_kind.With_subkind.is_immediate_or_null kind
    then Word_int
    else Word_val
  | Naked_number (Naked_int64 | Naked_nativeint | Naked_immediate) -> Word_int
  | Naked_number Naked_int32 ->
    (* This only reads and writes 32 bits, but will sign extend upon reading. *)
    Thirtytwo_signed
  | Naked_number Naked_int16 -> Sixteen_signed
  | Naked_number Naked_int8 -> Byte_signed
  | Naked_number Naked_float -> Double
  | Naked_number Naked_float32 -> Single { reg = Float32 }
  (* SIMD memory operations are default unaligned. Aligned bigarray operations
     are handled separately via cmm. *)
  | Naked_number Naked_vec128 -> Onetwentyeight_unaligned
  | Naked_number Naked_vec256 -> Twofiftysix_unaligned
  | Naked_number Naked_vec512 -> Fivetwelve_unaligned
  | Naked_number Naked_mask -> Word_mask
  | Region | Rec_info ->
    Misc.fatal_errorf "Bad kind %a for [memory_chunk_of_kind]"
      Flambda_kind.With_subkind.print kind

let memory_chunk_of_non_scannable_kind kind : Cmm.memory_chunk =
  match memory_chunk_of_kind kind with
  | Word_val -> Word_int
  | ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
    | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
    | Word_code_pointer | Word_out_of_heap_data_pointer | Single _ | Double
    | Onetwentyeight_unaligned | Onetwentyeight_aligned | Twofiftysix_unaligned
    | Twofiftysix_aligned | Fivetwelve_unaligned | Fivetwelve_aligned
    | Word_mask ) as mem ->
    mem

let machtype_of_kinded_parameter p = Bound_parameter.kind p |> machtype_of_kind

let param_machtype_of_kinded_parameter bp : _ To_cmm_env.param_type =
  let k = Bound_parameter.kind bp in
  match[@ocaml.warning "-4"] Flambda_kind.With_subkind.kind k with
  | Rec_info -> Skip_param
  | _ -> Param (machtype_of_kind k)

let targetint ~dbg t =
  match Targetint_32_64.repr t with
  | Int32 i -> int32 ~dbg i
  | Int64 i -> int64 ~dbg i

let tag_targetint t = Targetint_32_64.(add (shift_left t 1) (one Sixty_four))

(* We shouldn't really be converting to [nativeint] but the definition of the
   Cmm term language currently requires this. *)
let nativeint_of_targetint t =
  match Targetint_32_64.repr t with
  | Int32 i -> Nativeint.of_int32 i
  | Int64 i -> Int64.to_nativeint i

let name0 ?consider_inlining_effectful_expressions env res name =
  Name.pattern_match name
    ~var:(fun v ->
      To_cmm_env.inline_variable ?consider_inlining_effectful_expressions env
        res v)
    ~symbol:(fun s ->
      let sym = To_cmm_result.symbol res s in
      (* CR mshinwell: fix debuginfo? *)
      To_cmm_env.
        { env;
          res;
          expr =
            { cmm = symbol ~dbg:Debuginfo.none sym;
              free_vars = Backend_var.Set.empty;
              effs = Ece.pure_can_be_duplicated
            }
        })

let name env name = name0 env name

let rec const ~dbg cst =
  match Reg_width_const.descr cst with
  | Naked_immediate i ->
    targetint ~dbg (Target_ocaml_int.to_targetint Sixty_four i)
  | Tagged_immediate i ->
    targetint ~dbg (tag_targetint (Target_ocaml_int.to_targetint Sixty_four i))
  | Naked_float32 f ->
    float32 ~dbg (Numeric_types.Float32_by_bit_pattern.to_bits f)
  | Naked_float f -> float ~dbg (Numeric_types.Float_by_bit_pattern.to_float f)
  | Naked_int8 i -> int32 ~dbg (Int32.of_int (Numeric_types.Int8.to_int i))
  | Naked_int16 i -> int32 ~dbg (Int32.of_int (Numeric_types.Int16.to_int i))
  | Naked_int32 i -> int32 ~dbg i
  | Naked_int64 i -> int64 ~dbg i
  | Naked_vec128 i ->
    let { Vector_types.Vec128.Bit_pattern.word0; word1 } =
      Vector_types.Vec128.Bit_pattern.to_bits i
    in
    vec128 ~dbg { word0; word1 }
  | Naked_vec256 i ->
    let { Vector_types.Vec256.Bit_pattern.word0; word1; word2; word3 } =
      Vector_types.Vec256.Bit_pattern.to_bits i
    in
    vec256 ~dbg { word0; word1; word2; word3 }
  | Naked_vec512 i ->
    let { Vector_types.Vec512.Bit_pattern.word0;
          word1;
          word2;
          word3;
          word4;
          word5;
          word6;
          word7
        } =
      Vector_types.Vec512.Bit_pattern.to_bits i
    in
    vec512 ~dbg { word0; word1; word2; word3; word4; word5; word6; word7 }
  | Naked_mask v ->
    let { Vector_types.Mask.Bit_pattern.word0 } =
      Vector_types.Mask.Bit_pattern.to_bits v
    in
    mask ~dbg word0
  | Naked_nativeint t -> targetint ~dbg t
  | Null -> targetint ~dbg (Targetint_32_64.zero Sixty_four)
  | Poison (kind, name) ->
    const ~dbg
      (Reg_width_const.of_int_of_kind Sixty_four kind (String.hash name))

let simple ?consider_inlining_effectful_expressions ~dbg env res s =
  Simple.pattern_match s
    ~name:(fun n ~coercion:_ ->
      name0 ?consider_inlining_effectful_expressions env res n)
    ~const:(fun c ->
      To_cmm_env.
        { env;
          res;
          expr =
            { cmm = const ~dbg c;
              free_vars = Backend_var.Set.empty;
              effs = Ece.pure_can_be_duplicated
            }
        })

let name_static res name =
  Name.pattern_match name
    ~var:(fun v -> `Var v)
    ~symbol:(fun s ->
      `Static_data [symbol_address (To_cmm_result.symbol res s)])

let rec const_static cst : Cmm.data_item list =
  match Reg_width_const.descr cst with
  | Naked_immediate i ->
    [cint (nativeint_of_targetint (Target_ocaml_int.to_targetint Sixty_four i))]
  | Tagged_immediate i ->
    [ cint
        (nativeint_of_targetint
           (tag_targetint (Target_ocaml_int.to_targetint Sixty_four i))) ]
  | Naked_float f -> [cfloat (Numeric_types.Float_by_bit_pattern.to_float f)]
  | Naked_float32 f ->
    (* Statically-allocated float32 values are zero padded. We must explicitly
       add the padding otherwise subsequent values will be misaligned. If this
       code is ever used on big-endian systems (which seems unlikely), this
       needs checking. (It should be fine so long as a 32-bit load is used.) *)
    [cfloat32 (Numeric_types.Float32_by_bit_pattern.to_bits f); cint32 0l]
  | Naked_int32 i ->
    (* Just in case of future big endian support, this is also written
       explicitly in two halves. *)
    [cint32 i; cint32 0l]
  | Naked_int16 i ->
    (* In keeping with Naked_float32, this is padded to 8 bytes, but it's not
       obvious to me why we are doing this instead of requiring alignment on
       other values that need it. *)
    [Cint16 (Numeric_types.Int16.to_int i); Cskip 6]
  | Naked_int8 i -> [Cint8 (Numeric_types.Int8.to_int i); Cskip 7]
  | Naked_int64 i ->
    (* We don't use To_cmm for 32-bit targets, so nativeint is 64 bits. *)
    [cint (Int64.to_nativeint i)]
  | Naked_nativeint t -> [cint (nativeint_of_targetint t)]
  | Naked_vec128 v ->
    let { Vector_types.Vec128.Bit_pattern.word0; word1 } =
      Vector_types.Vec128.Bit_pattern.to_bits v
    in
    [cvec128 { word0; word1 }]
  | Naked_vec256 v ->
    let { Vector_types.Vec256.Bit_pattern.word0; word1; word2; word3 } =
      Vector_types.Vec256.Bit_pattern.to_bits v
    in
    [cvec256 { word0; word1; word2; word3 }]
  | Naked_vec512 v ->
    let { Vector_types.Vec512.Bit_pattern.word0;
          word1;
          word2;
          word3;
          word4;
          word5;
          word6;
          word7
        } =
      Vector_types.Vec512.Bit_pattern.to_bits v
    in
    [cvec512 { word0; word1; word2; word3; word4; word5; word6; word7 }]
  | Naked_mask v ->
    let { Vector_types.Mask.Bit_pattern.word0 } =
      Vector_types.Mask.Bit_pattern.to_bits v
    in
    [cint (Int64.to_nativeint word0)]
  | Null -> [cint 0n]
  | Poison (kind, name) ->
    const_static
      (Reg_width_const.of_int_of_kind Sixty_four kind (String.hash name))

let simple_static res s =
  Simple.pattern_match s
    ~name:(fun n ~coercion:_ -> name_static res n)
    ~const:(fun c -> `Static_data (const_static c))

let simple_list ?consider_inlining_effectful_expressions ~dbg env res l =
  (* Note that [To_cmm_primitive] relies on this function translating the
     [Simple] at the head of the list first. *)
  let aux (list, acc_free_vars, env, res, acc_effs) x =
    let To_cmm_env.{ env; res; expr = { cmm; free_vars; effs } } =
      simple ?consider_inlining_effectful_expressions ~dbg env res x
    in
    let free_vars = Backend_var.Set.union acc_free_vars free_vars in
    cmm :: list, free_vars, env, res, Ece.join acc_effs effs
  in
  let args, free_vars, env, res, effs =
    List.fold_left aux
      ([], Backend_var.Set.empty, env, res, Ece.pure_can_be_duplicated)
      l
  in
  List.rev args, free_vars, env, res, effs

let bound_parameters_aux ~f ~needed_by_phantom_let env l =
  let flambda_vars =
    List.map
      (fun bp ->
        let var, debug_uid = Bound_parameter.var_and_uid bp in
        var, debug_uid, ~needed_by_phantom_let:(needed_by_phantom_let var))
      (Bound_parameters.to_list l)
  in
  let env, cmm_vars = To_cmm_env.create_bound_parameters env flambda_vars in
  let vars =
    List.map2 (fun v v' -> v, f v') cmm_vars (Bound_parameters.to_list l)
  in
  env, vars

let continuation_bound_parameters env l ~num_occurrences_of_params =
  let needed_by_phantom_let var =
    Num_occurrences.By_name_mode.needed_by_phantom_let
      (Option.value ~default:Num_occurrences.By_name_mode.zero
         (Variable.Map.find_opt var num_occurrences_of_params))
      var
  in
  bound_parameters_aux ~f:param_machtype_of_kinded_parameter
    ~needed_by_phantom_let env l

let function_bound_parameters env l ~free_names_of_body =
  let needed_by_phantom_let var =
    match (free_names_of_body : _ Or_unknown.t) with
    | Unknown -> false
    | Known free_names ->
      Name_occurrences.variable_needed_by_phantom_let free_names var
  in
  bound_parameters_aux ~f:machtype_of_kinded_parameter ~needed_by_phantom_let
    env l

let invalid res ~message =
  let message_sym, res =
    match To_cmm_result.invalid_message_symbol res ~message with
    | None ->
      let message_sym =
        Symbol.manufacture (Current_unit.get_cu_exn ()) "invalid"
      in
      let res =
        Cmm_helpers.emit_string_constant
          (To_cmm_result.symbol res message_sym)
          message []
        |> To_cmm_result.add_archive_data_items res
      in
      let res =
        To_cmm_result.add_invalid_message_symbol res message_sym ~message
      in
      message_sym, res
    | Some message_sym -> message_sym, res
  in
  let cmm_symbol = To_cmm_result.symbol res message_sym in
  Cmm.Cinvalid { message; symbol = cmm_symbol }, res

module Update_kind = struct
  type kind =
    | Pointer
    | Immediate
    | Naked_int8
    | Naked_int16
    | Naked_int32
    | Naked_int64
    | Naked_float
    | Naked_float32
    | Naked_vec128
    | Naked_vec256
    | Naked_vec512
    | Naked_mask

  (* The [stride] is the number of bytes by which an [index] supplied to
     [make_update], below, needs to be multiplied to get the byte offset into
     the corresponding block. Note that [stride] may be smaller than the width
     of the value being written, for example in the [Naked_vec128] case, where
     addressing is still field-based but the values being written actually
     occupy two fields. *)
  type t =
    { kind : kind;
      stride : int
    }

  let () =
    assert (Arch.size_addr = 8);
    assert (Arch.size_float = 8)

  let field_size_in_words t =
    match t.kind with
    | Pointer | Immediate | Naked_int8 | Naked_int16 | Naked_int32 | Naked_int64
    | Naked_float | Naked_float32 | Naked_mask ->
      1
    | Naked_vec128 -> 2
    | Naked_vec256 -> 4
    | Naked_vec512 -> 8

  let pointers = { kind = Pointer; stride = Arch.size_addr }

  let tagged_immediates = { kind = Immediate; stride = Arch.size_addr }

  let naked_int8s = { kind = Naked_int8; stride = 1 }

  let naked_int16s = { kind = Naked_int16; stride = 2 }

  let naked_int32s = { kind = Naked_int32; stride = 4 }

  let naked_int64s = { kind = Naked_int64; stride = 8 }

  let naked_floats = { kind = Naked_float; stride = Arch.size_float }

  let naked_float32s = { kind = Naked_float32; stride = 4 }

  let naked_vec128s = { kind = Naked_vec128; stride = 16 }

  let naked_vec256s = { kind = Naked_vec256; stride = 32 }

  let naked_vec512s = { kind = Naked_vec512; stride = 64 }

  let naked_int8_fields = { kind = Naked_int8; stride = Arch.size_addr }

  let naked_int16_fields = { kind = Naked_int16; stride = Arch.size_addr }

  let naked_int32_fields = { kind = Naked_int32; stride = Arch.size_addr }

  let naked_float32_fields = { kind = Naked_float32; stride = Arch.size_addr }

  let naked_vec128_fields = { kind = Naked_vec128; stride = Arch.size_addr }

  let naked_vec256_fields = { kind = Naked_vec256; stride = Arch.size_addr }

  let naked_vec512_fields = { kind = Naked_vec512; stride = Arch.size_addr }

  let naked_mask_fields = { kind = Naked_mask; stride = Arch.size_addr }
end

let make_update env res dbg ({ kind; stride } : Update_kind.t) ~symbol var
    ~index ~prev_updates =
  let To_cmm_env.{ env; res; expr = { cmm = field_value; free_vars; effs } } =
    To_cmm_env.inline_variable env res var
  in
  let cmm =
    let must_use_setfield : Lambda.immediate_or_pointer option =
      (* The GC must see static field updates, due to differences in how global
         roots are handled. *)
      match kind with
      | Pointer -> Some Pointer
      | Immediate ->
        (* See [caml_initialize]; we can avoid this function in this case. *)
        None
      | Naked_int8 | Naked_int16 | Naked_int32 | Naked_int64 | Naked_float
      | Naked_float32 | Naked_vec128 | Naked_vec256 | Naked_vec512 | Naked_mask
        ->
        (* The GC never sees these fields, so we can avoid using
           [caml_initialize]. This is important as it significantly reduces the
           complexity of the statically-allocated inconstant unboxed int32 array
           case, which otherwise would have to use 64-bit writes. *)
        None
    in
    match must_use_setfield with
    | Some imm_or_ptr ->
      assert (stride = Arch.size_addr);
      Cmm_helpers.setfield index imm_or_ptr Root_initialization symbol
        field_value dbg
    | None ->
      let memory_chunk : Cmm.memory_chunk =
        match kind with
        | Pointer -> Word_val
        | Immediate -> Word_int
        | Naked_int8 | Naked_int16 ->
          (* CR layouts v5.1: we only support small integers in being
             sign-extended in word fields *)
          assert (stride = Arch.size_addr);
          Word_int
        | Naked_int32 ->
          (* Cmm expressions representing int32 values are always sign extended.
             By using [Word_int] in the "fields" cases (see [Update_kind],
             above) we maintain the convention that 32-bit integers in 64-bit
             fields are sign extended. *)
          if stride = Arch.size_addr then Word_int else Thirtytwo_signed
        | Naked_int64 -> Word_int
        | Naked_float -> Double
        | Naked_float32 ->
          (* In the case where [kind.stride > 4] we are relying on the fact that
             the data section is zero initialized, in order that the high 32
             bits of the 64-bit field are deterministic, which is important for
             build reproducibility. *)
          Single { reg = Float32 }
        | Naked_vec128 -> Onetwentyeight_unaligned
        | Naked_vec256 -> Twofiftysix_unaligned
        | Naked_vec512 -> Fivetwelve_unaligned
        | Naked_mask -> Word_mask
      in
      let addr = strided_field_address symbol ~stride ~index dbg in
      store ~dbg memory_chunk Initialization ~addr ~new_value:field_value
  in
  match[@warning "-4"] field_value with
  | Cvar v ->
    let env = To_cmm_env.add_symbol_init env v cmm in
    env, res, prev_updates
  | _ ->
    let update =
      match prev_updates with
      | None -> To_cmm_env.{ cmm; free_vars; effs }
      | Some (prev : To_cmm_env.expr_with_info) ->
        let cmm = sequence prev.cmm cmm in
        let free_vars = Backend_var.Set.union prev.free_vars free_vars in
        let effs = Ece.join prev.effs effs in
        To_cmm_env.{ cmm; free_vars; effs }
    in
    env, res, Some update

let check_arity arity args =
  Flambda_arity.cardinal_unarized arity = List.length args

let extended_machtype_of_return_arity arity =
  match Flambda_arity.unarize arity with
  | [] ->
    (* Functions that never return have arity 0. In that case, we use the most
       restrictive machtype to ensure that the return value of the function is
       not used. *)
    Extended_machtype.typ_void
  | [k] ->
    (* Regular functions with a single return value *)
    extended_machtype_of_kind k
  | arity ->
    (* Functions returning multiple values *)
    List.map extended_machtype_of_kind arity |> Array.concat

let alloc_mode_for_applications_to_cmx t =
  match t with
  | Alloc_mode.For_applications.Maybe_alloc_stack _ ->
    Cmx_format.Maybe_alloc_stack
  | Alloc_mode.For_applications.Not_alloc_stack _ -> Cmx_format.Not_alloc_stack

let alloc_mode_for_allocations_to_cmm t =
  match t with
  | Alloc_mode.For_allocations.Heap _ ->
    (* XXX todo propagate alloc_modes in cmm *)
    Cmm.Alloc_mode.Heap
  | Alloc_mode.For_allocations.Local _ ->
    assert (Flambda_features.stack_allocation_enabled ());
    Cmm.Alloc_mode.Local

let fail_if_apply_with_probe apply =
  match Flambda.Apply.probe apply with
  | None -> ()
  | Some _ ->
    Misc.fatal_errorf
      "[Apply] terms with a [probe] (i.e. that call a tracing probe) must \
       always be direct applications of an OCaml function:@ %a"
      Flambda.Apply.print apply

module Immediate_demand = struct
  open! Flambda.Import
  module KS = Flambda_kind.With_subkind
  module P = Flambda_primitive

  type param =
    | Immediate
    | Candidate of Variable.t
    | Other

  type demand =
    | Demanding
    | Depends_on of Variable.t
    | Bad

  type state =
    { mutable candidates : Variable.Set.t;
      mutable bad : Variable.Set.t;
      mutable demanded : Variable.Set.t;
      mutable pointers : Variable.Set.t;
      mutable dependents : Variable.t list Variable.Map.t;
      mutable originals : Variable.t Variable.Map.t;
      mutable bound : Variable.Set.t;
      mutable needs_producer : Variable.Set.t;
      mutable produced : Variable.Set.t;
      mutable unknown_producer : Variable.Set.t;
      mutable producers : Variable.t list Variable.Map.t;
      mutable stored : Variable.t Variable.Map.t;
      mutable continuations : Continuation.Set.t;
      mutable rebound_continuations : Continuation.Set.t;
      mutable entries : To_cmm_env.continuation_entries;
      get_code_metadata : Code_id.t -> Code_metadata.t
    }

  type uses =
    { scope_at_definition : Variable.Set.t;
      mutable used : bool;
      mutable immediates_at_uses : Variable.Set.t;
      testable : bool array;
      param_tests : Variable.Set.t option array;
      sibling_tests : Numbers.Int.Set.t option array
    }

  type facts =
    { scope : Variable.Set.t;
      names : Variable.t Variable.Map.t;
      immediates : Variable.Set.t;
      static_immediates : Variable.Set.t;
      tests : Variable.Set.t Variable.Map.t;
      uses : uses Continuation.Map.t
    }

  let is_immediate kind =
    Flambda_kind.equal (KS.kind kind) Flambda_kind.value
    && KS.is_immediate_or_null kind

  let no_facts =
    { scope = Variable.Set.empty;
      names = Variable.Map.empty;
      immediates = Variable.Set.empty;
      static_immediates = Variable.Set.empty;
      tests = Variable.Map.empty;
      uses = Continuation.Map.empty
    }

  let stored st var =
    match Variable.Map.find_opt var st.stored with
    | None -> var
    | Some stored -> stored

  let bind_fact st facts ~original var =
    let stored = stored st original in
    st.stored <- Variable.Map.add var stored st.stored;
    { facts with
      scope = Variable.Set.add var facts.scope;
      names = Variable.Map.add stored var facts.names
    }

  let bind_fact_params st facts ~original params =
    List.fold_left2
      (fun facts original param ->
        let var = Bound_parameter.var param in
        let facts =
          bind_fact st facts ~original:(Bound_parameter.var original) var
        in
        if is_immediate (Bound_parameter.kind param)
        then
          { facts with
            static_immediates = Variable.Set.add var facts.static_immediates
          }
        else facts)
      facts
      (Bound_parameters.to_list original)
      (Bound_parameters.to_list params)

  let exported st ~names vars =
    Variable.Set.fold
      (fun var exported ->
        let stored = stored st var in
        match Variable.Map.find_opt stored names with
        | Some current when Variable.equal current var ->
          Variable.Set.add stored exported
        | Some _ | None -> exported)
      vars Variable.Set.empty

  let bind_continuation st original =
    if Continuation.Set.mem original st.continuations
    then
      st.rebound_continuations
        <- Continuation.Set.add original st.rebound_continuations
    else st.continuations <- Continuation.Set.add original st.continuations

  let original st var =
    match Variable.Map.find_opt var st.originals with
    | None -> var
    | Some original -> original

  let bind st ~original var =
    st.originals <- Variable.Map.add var original st.originals

  let immediate_binding st original =
    st.bound <- Variable.Set.add original st.bound

  let unknown_producer st var =
    st.bound <- Variable.Set.add var st.bound;
    st.unknown_producer <- Variable.Set.add var st.unknown_producer

  let produced_binding st original =
    st.bound <- Variable.Set.add original st.bound;
    st.needs_producer <- Variable.Set.add original st.needs_producer

  let is_pointer st simple =
    Simple.pattern_match' simple
      ~const:(fun _ -> false)
      ~symbol:(fun _ ~coercion:_ -> true)
      ~var:(fun var ~coercion:_ ->
        Variable.Set.mem (original st var) st.pointers)

  let use st demand simple =
    (match demand with
    | Depends_on on when is_pointer st simple ->
      st.bad <- Variable.Set.add on st.bad
    | Demanding | Bad | Depends_on _ -> ());
    Simple.pattern_match' simple
      ~const:(fun _ -> ())
      ~symbol:(fun _ ~coercion:_ -> ())
      ~var:(fun var ~coercion:_ ->
        let var = original st var in
        match demand with
        | Demanding -> st.demanded <- Variable.Set.add var st.demanded
        | Bad -> st.bad <- Variable.Set.add var st.bad
        | Depends_on on ->
          let dependents =
            match Variable.Map.find_opt on st.dependents with
            | None -> [var]
            | Some dependents -> var :: dependents
          in
          st.dependents <- Variable.Map.add on dependents st.dependents)

  let produce st var simple =
    st.produced <- Variable.Set.add var st.produced;
    Simple.pattern_match' simple
      ~const:(fun _ -> ())
      ~symbol:(fun _ ~coercion:_ -> unknown_producer st var)
      ~var:(fun producer ~coercion:_ ->
        let producer = original st producer in
        let producers =
          match Variable.Map.find_opt var st.producers with
          | None -> [producer]
          | Some producers -> producer :: producers
        in
        st.producers <- Variable.Map.add var producers st.producers)

  let produce_param st param simple =
    match param with
    | Candidate var -> produce st var simple
    | Immediate | Other -> ()

  let unknown_producer_of_param st param =
    match param with
    | Candidate var -> unknown_producer st var
    | Immediate | Other -> ()

  let use_free_names st free_names =
    Name_occurrences.fold_variables free_names ~init:() ~f:(fun () var ->
        st.bad <- Variable.Set.add (original st var) st.bad)

  let demand_of_bool demanding = if demanding then Demanding else Bad

  let demand_of_param param =
    match param with
    | Immediate -> Demanding
    | Candidate var -> Depends_on var
    | Other -> Bad

  let describe_params st ~is_exn_handler ~original params =
    List.map2
      (fun original param ->
        let original = Bound_parameter.var original in
        bind st ~original (Bound_parameter.var param);
        let kind = Bound_parameter.kind param in
        if
          is_exn_handler
          || not (Flambda_kind.equal (KS.kind kind) Flambda_kind.value)
        then (
          unknown_producer st original;
          st.bad <- Variable.Set.add original st.bad;
          Other)
        else if KS.is_immediate_or_null kind
        then (
          immediate_binding st original;
          Immediate)
        else (
          produced_binding st original;
          st.candidates <- Variable.Set.add original st.candidates;
          Candidate original))
      (Bound_parameters.to_list original)
      (Bound_parameters.to_list params)

  let unary_demand (prim : P.unary_primitive) =
    match[@warning "-4"] prim with
    | Untag_immediate
    | Boolean_not Tagged_bool
    | Int_arith (Tagged_immediate, _)
    | Num_conv { src = Tagged_immediate; dst = _ }
    | Reinterpret_64_bit_word Tagged_int63_as_unboxed_int64 ->
      Demanding
    | Refine_subkind kind | Opaque_identity { middle_end_only = _; kind } ->
      demand_of_bool (is_immediate kind)
    | _ -> Bad

  let binary_demand (prim : P.binary_primitive) =
    match[@warning "-4"] prim with
    | Int_arith (Tagged_immediate, _) | Int_comp (Tagged_immediate, _) ->
      Demanding, Demanding
    | Int_shift (Tagged_immediate, _) -> Demanding, Bad
    | Array_load _ -> Bad, Demanding
    | Block_set
        { kind = Values { field_kind = Immediate | Immediate_or_null; _ }; _ }
      ->
      Bad, Demanding
    | _ -> Bad, Bad

  let ternary_demand (prim : P.ternary_primitive) =
    match[@warning "-4"] prim with
    | Array_set (_, Immediates) -> Bad, Demanding, Demanding
    | Array_set (_, _) -> Bad, Demanding, Bad
    | _ -> Bad, Bad, Bad

  let immediate_slot value_slot =
    Flambda_kind.equal (Value_slot.kind value_slot) Flambda_kind.value
    && Value_slot.is_always_immediate value_slot

  let produces_immediate (prim : P.t) =
    match[@warning "-4"] P.result_kind prim, prim with
    | Unit, _ -> true
    | Singleton _, prim -> (
      match[@warning "-4"] prim with
      | Unary (Reinterpret_64_bit_word Unboxed_int64_as_tagged_int63, _) -> true
      | Unary
          ( ( Tag_immediate | Array_length _
            | Boolean_not Tagged_bool
            | Int_arith (Tagged_immediate, _)
            | Num_conv { src = _; dst = Tagged_immediate }
            | Block_load
                { kind =
                    ( Values { field_kind = Immediate | Immediate_or_null; _ }
                    | Mixed
                        { field_kind =
                            Value_prefix (Immediate | Immediate_or_null);
                          _
                        } );
                  _
                } ),
            _ )
      | Binary
          ( ( Int_arith (Tagged_immediate, _)
            | Int_shift (Tagged_immediate, _)
            | Array_load (_, Immediates, _) ),
            _,
            _ ) ->
        true
      | Unary
          ( (Refine_subkind kind | Opaque_identity { middle_end_only = _; kind }),
            _ ) ->
        is_immediate kind
      | Unary (Project_value_slot { value_slot; project_from = _ }, _) ->
        immediate_slot value_slot
      | _ -> false)

  let variadic_demands (prim : P.variadic_primitive) args =
    match[@warning "-4"] prim with
    | Make_block (Values (_, kinds), _, _)
      when List.compare_lengths kinds args = 0 ->
      List.map (fun kind -> demand_of_bool (is_immediate kind)) kinds
    | Make_array (Immediates, _, _) -> List.map (fun _ -> Demanding) args
    | _ -> List.map (fun _ -> Bad) args

  let primitive st (prim : P.t) =
    match prim with
    | Unary (prim, arg) -> use st (unary_demand prim) arg
    | Binary (prim, arg1, arg2) ->
      let demand1, demand2 = binary_demand prim in
      use st demand1 arg1;
      use st demand2 arg2
    | Ternary (prim, arg1, arg2, arg3) ->
      let demand1, demand2, demand3 = ternary_demand prim in
      use st demand1 arg1;
      use st demand2 arg2;
      use st demand3 arg3
    | Variadic (prim, args) ->
      List.iter2 (use st) (variadic_demands prim args) args
    | Nullary _ | Quaternary _ -> List.iter (use st Bad) (P.args prim)

  let retypeable (prim : P.t) =
    match[@warning "-4"] prim with
    | Unary ((Block_load _ | Project_value_slot _), _)
    | Binary ((Array_load _ | Atomic_load _ | Read_offset _), _, _) ->
      true
    | _ -> false

  let other_named st ~(original : Bound_pattern.t)
      (bound_pattern : Bound_pattern.t) (named : Named.t) =
    match[@warning "-4"] original, bound_pattern, named with
    | Singleton original, Singleton var, Prim (prim, _) ->
      let original = Bound_var.var original in
      bind st ~original (Bound_var.var var);
      if produces_immediate prim
      then immediate_binding st original
      else unknown_producer st original;
      if
        Flambda_kind.equal (P.result_kind' prim) Flambda_kind.value
        && not (retypeable prim || produces_immediate prim)
      then st.pointers <- Variable.Set.add original st.pointers
      else st.candidates <- Variable.Set.add original st.candidates;
      primitive st prim
    | _, Set_of_closures bound_vars, Set_of_closures (set_of_closures, _) ->
      List.iter
        (fun var ->
          unknown_producer st (Bound_var.var var);
          st.pointers <- Variable.Set.add (Bound_var.var var) st.pointers)
        bound_vars;
      let value_slots = Set_of_closures.value_slots set_of_closures in
      let other_free_names =
        Value_slot.Map.fold
          (fun value_slot simple free_names ->
            if immediate_slot value_slot
            then free_names
            else Name_occurrences.union free_names (Simple.free_names simple))
          value_slots
          (Function_declarations.free_names
             (Set_of_closures.function_decls set_of_closures))
      in
      use_free_names st other_free_names;
      Value_slot.Map.iter
        (fun value_slot simple ->
          if immediate_slot value_slot then use st Demanding simple)
        value_slots
    | _, _, _ -> use_free_names st (Named.free_names named)

  let transparent_alias (named : Named.t) =
    match[@warning "-4"] named with
    | Simple simple -> Some simple
    | Prim (Unary (Opaque_identity { middle_end_only = true; kind }, simple), _)
      when not (is_immediate kind) ->
      Some simple
    | _ -> None

  let named st ~(original : Bound_pattern.t) (bound_pattern : Bound_pattern.t)
      (named : Named.t) =
    match[@warning "-4"] original, bound_pattern, transparent_alias named with
    | Singleton original, Singleton var, Some simple ->
      let original = Bound_var.var original in
      bind st ~original (Bound_var.var var);
      if is_pointer st simple
      then st.pointers <- Variable.Set.add original st.pointers;
      st.candidates <- Variable.Set.add original st.candidates;
      produced_binding st original;
      produce st original simple;
      use st (Depends_on original) simple
    | _, _, (Some _ | None) -> other_named st ~original bound_pattern named

  let apply_cont st conts apply_cont =
    let args = Apply_cont.args apply_cont in
    match
      Continuation.Map.find_opt (Apply_cont.continuation apply_cont) conts
    with
    | Some params when List.compare_lengths params args = 0 ->
      List.iter2
        (fun param arg ->
          produce_param st param arg;
          use st (demand_of_param param) arg)
        params args
    | Some params ->
      List.iter (unknown_producer_of_param st) params;
      List.iter (use st Bad) args
    | None -> List.iter (use st Bad) args

  let callee_metadata st apply =
    match[@warning "-4"] Apply.call_kind apply with
    | Function { function_call = Direct code_id } ->
      Some (st.get_code_metadata code_id)
    | _ -> None

  let callee_kinds callee_metadata ~arity kinds =
    match callee_metadata with
    | None -> kinds
    | Some metadata ->
      let callee_kinds = Flambda_arity.unarize (arity metadata) in
      if List.compare_lengths callee_kinds kinds = 0
      then callee_kinds
      else kinds

  let apply st conts apply =
    let args = Apply.args apply in
    let callee_metadata = callee_metadata st apply in
    let kinds = Flambda_arity.unarize (Apply.args_arity apply) in
    let arg_callee_kinds =
      callee_kinds callee_metadata ~arity:Code_metadata.params_arity kinds
    in
    if List.compare_lengths kinds args = 0
    then
      List.iter2
        (fun (kind, callee_kind) arg ->
          use st
            (demand_of_bool (is_immediate kind || is_immediate callee_kind))
            arg)
        (List.combine kinds arg_callee_kinds)
        args
    else List.iter (use st Bad) args;
    (match Apply.continuation apply with
    | Never_returns -> ()
    | Return k -> (
      match Continuation.Map.find_opt k conts with
      | None -> ()
      | Some params ->
        let kinds = Flambda_arity.unarize (Apply.return_arity apply) in
        let result_callee_kinds =
          callee_kinds callee_metadata ~arity:Code_metadata.result_arity kinds
        in
        if List.compare_lengths kinds params = 0
        then
          List.iter2
            (fun (kind, callee_kind) param ->
              match param with
              | Candidate var ->
                if is_immediate kind || is_immediate callee_kind
                then st.produced <- Variable.Set.add var st.produced
                else unknown_producer st var
              | Immediate | Other -> ())
            (List.combine kinds result_callee_kinds)
            params
        else List.iter (unknown_producer_of_param st) params));
    use_free_names st
      (Apply.free_names
         (Apply.with_args apply [] ~args_arity:Flambda_arity.nullary))

  let tests_of_simple facts simple =
    Simple.pattern_match' simple
      ~const:(fun _ -> None)
      ~symbol:(fun _ ~coercion:_ -> None)
      ~var:(fun var ~coercion:_ -> Variable.Map.find_opt var facts.tests)

  let is_zero const =
    let is_zero = function
      | None -> false
      | Some i -> Target_ocaml_int.equal i (Target_ocaml_int.zero Sixty_four)
    in
    is_zero (Reg_width_const.is_naked_immediate const)
    || is_zero (Reg_width_const.is_tagged_immediate const)

  let record_use facts k args =
    match Continuation.Map.find_opt k facts.uses with
    | None -> ()
    | Some uses -> (
      let visible var = Variable.Set.mem var uses.scope_at_definition in
      let immediates = Variable.Set.filter visible facts.immediates in
      uses.immediates_at_uses
        <- (if uses.used
            then Variable.Set.inter uses.immediates_at_uses immediates
            else immediates);
      uses.used <- true;
      let meet inter tested1 tested2 =
        match tested1, tested2 with
        | None, tested | tested, None -> tested
        | Some tested1, Some tested2 -> Some (inter tested1 tested2)
      in
      let record i ~tested ~siblings =
        if uses.testable.(i)
        then (
          uses.param_tests.(i)
            <- meet Variable.Set.inter uses.param_tests.(i) tested;
          uses.sibling_tests.(i)
            <- meet Numbers.Int.Set.inter uses.sibling_tests.(i) siblings)
      in
      match args with
      | Some args
        when List.compare_length_with args (Array.length uses.param_tests) = 0
        ->
        let args = Array.of_list args in
        let variable arg = Option.map fst (Simple.must_be_var arg) in
        let immediate_args =
          let immediate_args = ref Numbers.Int.Set.empty in
          Array.iteri
            (fun i arg ->
              if
                Simple.pattern_match' arg
                  ~const:(fun _ -> true)
                  ~symbol:(fun _ ~coercion:_ -> false)
                  ~var:(fun var ~coercion:_ ->
                    Variable.Set.mem var facts.immediates
                    || Variable.Set.mem var facts.static_immediates)
              then immediate_args := Numbers.Int.Set.add i !immediate_args)
            args;
          !immediate_args
        in
        Array.iteri
          (fun i arg ->
            if uses.testable.(i)
            then
              Simple.pattern_match' arg
                ~const:(fun const ->
                  if is_zero const
                  then ()
                  else
                    record i ~tested:(Some immediates)
                      ~siblings:(Some immediate_args))
                ~symbol:(fun _ ~coercion:_ ->
                  record i ~tested:(Some immediates)
                    ~siblings:(Some immediate_args))
                ~var:(fun _ ~coercion:_ ->
                  match tests_of_simple facts arg with
                  | None ->
                    record i ~tested:(Some immediates)
                      ~siblings:(Some immediate_args)
                  | Some tested ->
                    let siblings = ref immediate_args in
                    Array.iteri
                      (fun j arg ->
                        match variable arg with
                        | Some var when Variable.Set.mem var tested ->
                          siblings := Numbers.Int.Set.add j !siblings
                        | Some _ | None -> ())
                      args;
                    record i
                      ~tested:
                        (Some
                           (Variable.Set.union immediates
                              (Variable.Set.filter visible tested)))
                      ~siblings:(Some !siblings)))
          args
      | Some _ | None ->
        Array.iteri
          (fun i _ ->
            record i ~tested:(Some immediates)
              ~siblings:(Some Numbers.Int.Set.empty))
          uses.param_tests)

  let bind_fact_pattern st facts ~(original : Bound_pattern.t)
      (pattern : Bound_pattern.t) (named : Named.t) =
    match[@warning "-4"] original, pattern, named with
    | Singleton original, Singleton bound, _ -> (
      let bound = Bound_var.var bound in
      let facts = bind_fact st facts ~original:(Bound_var.var original) bound in
      let facts =
        match[@warning "-4"] named with
        | Prim (prim, _) when produces_immediate prim ->
          { facts with
            static_immediates = Variable.Set.add bound facts.static_immediates
          }
        | _ -> facts
      in
      let tested =
        match[@warning "-4"] named with
        | Simple simple
        | Prim (Unary ((Tag_immediate | Untag_immediate), simple), _) ->
          tests_of_simple facts simple
        | Prim (Unary (Is_int _, simple), _) ->
          Simple.pattern_match' simple
            ~const:(fun _ -> None)
            ~symbol:(fun _ ~coercion:_ -> None)
            ~var:(fun var ~coercion:_ -> Some (Variable.Set.singleton var))
        | _ -> None
      in
      match tested with
      | None -> facts
      | Some tested ->
        { facts with tests = Variable.Map.add bound tested facts.tests })
    | Set_of_closures originals, Set_of_closures bound, _
      when List.compare_lengths originals bound = 0 ->
      List.fold_left2
        (fun facts original bound ->
          bind_fact st facts ~original:(Bound_var.var original)
            (Bound_var.var bound))
        facts originals bound
    | _, _, _ -> facts

  let rec expr st conts facts e =
    match Expr.descr e with
    | Let let_expr ->
      let original = Let.original_bound_pattern let_expr in
      Let.pattern_match' let_expr
        ~f:(fun bound_pattern ~num_occurrences_of_bound_vars:_ ~body ->
          let facts =
            match Bound_pattern.name_mode bound_pattern with
            | Normal ->
              let defining_expr = Let.defining_expr let_expr in
              named st ~original bound_pattern defining_expr;
              bind_fact_pattern st facts ~original bound_pattern defining_expr
            | Phantom | In_types -> facts
          in
          expr st conts facts body)
    | Let_cont (Non_recursive { handler; _ }) ->
      let original_continuation =
        Non_recursive_let_cont_handler.original_continuation handler
      in
      bind_continuation st original_continuation;
      Non_recursive_let_cont_handler.pattern_match handler ~f:(fun k ~body ->
          let handler = Non_recursive_let_cont_handler.handler handler in
          let original = Continuation_handler.original_params handler in
          let is_exn_handler = Continuation_handler.is_exn_handler handler in
          Continuation_handler.pattern_match' handler
            ~f:(fun
                bound_params
                ~num_occurrences_of_params:_
                ~handler:handler_body
              ->
              let params =
                describe_params st ~is_exn_handler ~original bound_params
              in
              let uses =
                { scope_at_definition = facts.scope;
                  used = false;
                  immediates_at_uses = Variable.Set.empty;
                  testable =
                    Array.of_list
                      (List.map
                         (fun param ->
                           Flambda_kind.equal
                             (KS.kind (Bound_parameter.kind param))
                             Flambda_kind.naked_immediate)
                         (Bound_parameters.to_list original));
                  param_tests = Array.make (List.length params) None;
                  sibling_tests = Array.make (List.length params) None
                }
              in
              let body_facts =
                if is_exn_handler
                then facts
                else
                  { facts with uses = Continuation.Map.add k uses facts.uses }
              in
              expr st (Continuation.Map.add k params conts) body_facts body;
              let param_tests =
                List.mapi
                  (fun i _ ->
                    match uses.param_tests.(i), uses.sibling_tests.(i) with
                    | Some tested, Some siblings when uses.used ->
                      tested, Numbers.Int.Set.elements siblings
                    | (Some _ | None), (Some _ | None) -> Variable.Set.empty, [])
                  params
              in
              let names = facts.names in
              st.entries
                <- Continuation.Map.add original_continuation
                     ( exported st ~names uses.immediates_at_uses,
                       List.map
                         (fun (tested, siblings) ->
                           exported st ~names tested, siblings)
                         param_tests )
                     st.entries;
              let facts =
                { facts with
                  immediates =
                    Variable.Set.union facts.immediates uses.immediates_at_uses
                }
              in
              let facts = bind_fact_params st facts ~original bound_params in
              let bound_params =
                List.map Bound_parameter.var
                  (Bound_parameters.to_list bound_params)
              in
              let facts =
                List.fold_left2
                  (fun facts param (tested, siblings) ->
                    let tested =
                      List.fold_left
                        (fun tested sibling ->
                          Variable.Set.add
                            (List.nth bound_params sibling)
                            tested)
                        tested siblings
                    in
                    if Variable.Set.is_empty tested
                    then facts
                    else
                      { facts with
                        tests = Variable.Map.add param tested facts.tests
                      })
                  facts bound_params param_tests
              in
              expr st conts facts handler_body))
    | Let_cont (Recursive handlers) ->
      let original =
        Recursive_let_cont_handlers.original_invariant_params handlers
      in
      Recursive_let_cont_handlers.pattern_match' handlers
        ~f:(fun
            ~invariant_params
            ~num_occurrences_of_invariant_params:_
            ~body
            handlers
          ->
          let facts = bind_fact_params st facts ~original invariant_params in
          let invariant_params =
            describe_params st ~is_exn_handler:false ~original invariant_params
          in
          let handlers = Continuation_handlers.to_map handlers in
          let conts =
            Continuation.Lmap.fold
              (fun k handler conts ->
                let original = Continuation_handler.original_params handler in
                let params =
                  Continuation_handler.pattern_match' handler
                    ~f:(fun params ~num_occurrences_of_params:_ ~handler:_ ->
                      describe_params st
                        ~is_exn_handler:
                          (Continuation_handler.is_exn_handler handler)
                        ~original params)
                in
                Continuation.Map.add k (invariant_params @ params) conts)
              handlers conts
          in
          Continuation.Lmap.iter
            (fun _ handler -> continuation_handler st conts facts handler)
            handlers;
          expr st conts facts body)
    | Apply apply_expr ->
      (match Apply.continuation apply_expr with
      | Never_returns -> ()
      | Return k -> record_use facts k None);
      apply st conts apply_expr
    | Apply_cont apply_cont_expr ->
      record_use facts
        (Apply_cont.continuation apply_cont_expr)
        (Some (Apply_cont.args apply_cont_expr));
      apply_cont st conts apply_cont_expr
    | Switch switch ->
      let scrutinee = Switch.scrutinee switch in
      use st Bad scrutinee;
      let tested = tests_of_simple facts scrutinee in
      Switch.iter switch ~f:(fun discriminant arm ->
          let action = Switch_arm.action arm in
          let facts =
            match tested with
            | Some tested
              when Target_ocaml_int.equal discriminant
                     (Target_ocaml_int.one Sixty_four) ->
              { facts with
                immediates = Variable.Set.union facts.immediates tested
              }
            | Some _ | None -> facts
          in
          record_use facts
            (Apply_cont.continuation action)
            (Some (Apply_cont.args action));
          apply_cont st conts action)
    | Invalid _ -> ()

  and continuation_handler st conts facts handler =
    let original = Continuation_handler.original_params handler in
    Continuation_handler.pattern_match' handler
      ~f:(fun params ~num_occurrences_of_params:_ ~handler:body ->
        let facts = bind_fact_params st facts ~original params in
        let (_ : param list) =
          describe_params st
            ~is_exn_handler:(Continuation_handler.is_exn_handler handler)
            ~original params
        in
        expr st conts facts body)

  let rec propagate st ~reached worklist =
    match worklist with
    | [] -> reached
    | var :: worklist ->
      let dependents =
        match Variable.Map.find_opt var st.dependents with
        | None -> []
        | Some dependents ->
          List.filter
            (fun dependent ->
              (not (Variable.Set.mem dependent reached))
              && not (Variable.Set.mem dependent st.bad))
            dependents
      in
      let reached =
        List.fold_left
          (fun reached dependent -> Variable.Set.add dependent reached)
          reached dependents
      in
      propagate st ~reached (List.rev_append dependents worklist)

  let propagate_bad st =
    st.bad
      <- Variable.Set.union st.bad
           (propagate st ~reached:Variable.Set.empty
              (Variable.Set.elements st.bad))

  let always_immediates st =
    let rec loop set =
      let set' =
        Variable.Set.filter
          (fun var ->
            match Variable.Map.find_opt var st.producers with
            | None -> true
            | Some producers ->
              List.for_all
                (fun producer -> Variable.Set.mem producer set)
                producers)
          set
      in
      if Variable.Set.equal set set' then set else loop set'
    in
    loop
      (Variable.Set.diff
         (Variable.Set.diff st.bound st.unknown_producer)
         (Variable.Set.diff st.needs_producer st.produced))

  let demanded_immediates ~get_code_metadata ~return_continuation ~params body =
    let st =
      { candidates = Variable.Set.empty;
        bad = Variable.Set.empty;
        demanded = Variable.Set.empty;
        pointers = Variable.Set.empty;
        dependents = Variable.Map.empty;
        originals = Variable.Map.empty;
        bound = Variable.Set.empty;
        needs_producer = Variable.Set.empty;
        produced = Variable.Set.empty;
        unknown_producer = Variable.Set.empty;
        producers = Variable.Map.empty;
        stored = Variable.Map.empty;
        continuations = Continuation.Set.empty;
        rebound_continuations = Continuation.Set.empty;
        entries = Continuation.Map.empty;
        get_code_metadata
      }
    in
    let conts =
      match return_continuation with
      | None -> Continuation.Map.empty
      | Some (return_continuation, result_arity) ->
        Continuation.Map.singleton return_continuation
          (List.map
             (fun kind -> if is_immediate kind then Immediate else Other)
             (Flambda_arity.unarize result_arity))
    in
    List.iter
      (fun param ->
        let kind = Bound_parameter.kind param in
        let var = Bound_parameter.var param in
        if is_immediate kind
        then immediate_binding st var
        else (
          unknown_producer st var;
          if Flambda_kind.equal (KS.kind kind) Flambda_kind.value
          then st.candidates <- Variable.Set.add var st.candidates))
      (Bound_parameters.to_list params);
    expr st conts (bind_fact_params st no_facts ~original:params params) body;
    st.bad <- Variable.Set.union st.bad st.pointers;
    propagate_bad st;
    let demanded = Variable.Set.diff st.demanded st.bad in
    let demanded =
      propagate st ~reached:demanded (Variable.Set.elements demanded)
    in
    st.bad
      <- Variable.Set.union st.bad (Variable.Set.diff st.candidates demanded);
    propagate_bad st;
    let entries =
      Continuation.Map.filter
        (fun k (immediates, param_tests) ->
          (not (Continuation.Set.mem k st.rebound_continuations))
          && not
               (Variable.Set.is_empty immediates
               && List.for_all
                    (fun (tested, siblings) ->
                      Variable.Set.is_empty tested
                      && match siblings with [] -> true | _ :: _ -> false)
                    param_tests))
        st.entries
    in
    ( Variable.Set.union
        (Variable.Set.diff st.candidates st.bad)
        (Variable.Set.inter (always_immediates st) st.needs_producer),
      entries )
end

let demanded_immediates = Immediate_demand.demanded_immediates

let refine_demanded_params env ~original params =
  Bound_parameters.create
    (List.map2
       (fun original param ->
         if To_cmm_env.is_demanded_original env (Bound_parameter.var original)
         then
           let kind = Bound_parameter.kind param in
           Bound_parameter.with_kind param
             (Flambda_kind.With_subkind.create Flambda_kind.value
                Tagged_immediate
                (Flambda_kind.With_subkind.nullable kind))
         else param)
       (Bound_parameters.to_list original)
       (Bound_parameters.to_list params))

module Cast_refinement = struct
  type env =
    { vars : Cmm.machtype Backend_var.Map.t;
      handlers : Cmm.machtype list Static_label.Map.t;
      return_type : Cmm.machtype
    }

  let join ty1 ty2 =
    match ty1, ty2 with
    | None, ty | ty, None -> ty
    | Some ty1, Some ty2 ->
      if Array.length ty1 <> Array.length ty2
      then Some ty1
      else
        Some
          (Array.map2
             (fun component1 component2 ->
               match Cmm.lub_component_opt component1 component2 with
               | Some component -> component
               | None -> component1)
             ty1 ty2)

  let is_component (component : Cmm.machtype_component) ty =
    match ty with
    | Some [| actual |] -> Cmm.equal_machtype_component actual component
    | Some _ | None -> false

  let is_call (expr : Cmm.expression) =
    match[@warning "-4"] expr with
    | Cop ((Capply _ | Cextcall _), _, _) -> true
    | _ -> false

  let cast ~expected (expr, ty) =
    if
      Cmm.equal_machtype expected Cmm.typ_int
      && is_component Val ty
      && not (is_call expr)
    then Cmm_helpers.value_as_int ~dbg:Debuginfo.none expr
    else expr

  let strip_cast (expr : Cmm.expression) =
    match[@warning "-4"] expr with
    | Cop (Creinterpret_cast Int64_of_value, [arg], _) -> arg
    | _ -> expr

  let bind_params env params =
    { env with
      vars =
        List.fold_left
          (fun vars (var, ty) ->
            Backend_var.Map.add (Backend_var.With_provenance.var var) ty vars)
          env.vars params
    }

  let rec expr env ~tail (e : Cmm.expression) :
      Cmm.expression * Cmm.machtype option =
    let leaf e ty =
      if tail then cast ~expected:env.return_type (e, ty), ty else e, ty
    in
    match e with
    | Cconst_int _ | Cconst_natint _ -> e, Some Cmm.typ_int
    | Cconst_symbol (sym, _) -> leaf e (Some sym.sym_type)
    | Cconst_float _ -> e, Some Cmm.typ_float
    | Cconst_float32 _ -> e, Some Cmm.typ_float32
    | Cconst_vec128 _ -> e, Some Cmm.typ_vec128
    | Cconst_vec256 _ -> e, Some Cmm.typ_vec256
    | Cconst_vec512 _ -> e, Some Cmm.typ_vec512
    | Cconst_mask _ -> e, Some Cmm.typ_mask
    | Cvar var ->
      leaf e
        (Some
           (match Backend_var.Map.find_opt var env.vars with
           | Some ty -> ty
           | None -> Cmm.typ_val))
    | Clet (var, defining_expr, original_body) -> (
      let defining_expr, defining_ty = expr env ~tail:false defining_expr in
      let body, body_ty =
        expr
          (bind_params env [var, Option.value defining_ty ~default:Cmm.typ_val])
          ~tail original_body
      in
      let ty = Option.bind defining_ty (fun _ -> body_ty) in
      match[@warning "-4"] original_body, body with
      | Cop (Creinterpret_cast Int64_of_value, _, _), Cvar body_var
        when Backend_var.same body_var (Backend_var.With_provenance.var var) ->
        defining_expr, ty
      | _, _ -> Clet (var, defining_expr, body), ty)
    | Cphantom_let (var, defining_expr, body) ->
      let body, ty = expr env ~tail body in
      Cphantom_let (var, defining_expr, body), ty
    | Cname_for_debugger (var, body) ->
      let body, ty = expr env ~tail body in
      Cname_for_debugger (var, body), ty
    | Ctuple exprs ->
      let exprs, tys = List.split (List.map (expr env ~tail:false) exprs) in
      ( Ctuple exprs,
        if List.for_all Option.is_some tys
        then Some (Array.concat (List.filter_map Fun.id tys))
        else None )
    | Cop (op, args, dbg) -> (
      let args, tys = List.split (List.map (expr env ~tail:false) args) in
      let args =
        match[@warning "-4"] op with
        | Cand | Ccmpi (Ceq | Cne) -> List.map strip_cast args
        | _ -> args
      in
      let e : Cmm.expression = Cop (op, args, dbg) in
      match[@warning "-4"] op, args, tys with
      | Creinterpret_cast Int64_of_value, [arg], [ty]
        when is_component Int ty ->
        arg, ty
      | _, _, _ when not (List.for_all Option.is_some tys) -> e, None
      | ( ( Craise _
          | Cextcall { returns = false; _ }
          | Capply { returns = false; _ } ),
          _,
          _ ) ->
        e, None
      | _, _, _ -> leaf e (Some (Select_utils.oper_result_type op)))
    | Csequence (expr1, expr2) ->
      let expr1, ty1 = expr env ~tail:false expr1 in
      let expr2, ty2 = expr env ~tail expr2 in
      Csequence (expr1, expr2), Option.bind ty1 (fun _ -> ty2)
    | Cifthenelse
        (cond, ifso_dbg, ifso_annot, ifso, ifnot_dbg, ifnot_annot, ifnot, dbg)
      ->
      let cond, cond_ty = expr env ~tail:false cond in
      let ifso, ifso_ty = expr env ~tail ifso in
      let ifnot, ifnot_ty = expr env ~tail ifnot in
      ( Cifthenelse
          (cond, ifso_dbg, ifso_annot, ifso, ifnot_dbg, ifnot_annot, ifnot, dbg),
        Option.bind cond_ty (fun _ -> join ifso_ty ifnot_ty) )
    | Cswitch (scrutinee, index, cases, dbg) ->
      let scrutinee, scrutinee_ty = expr env ~tail:false scrutinee in
      let ty = ref None in
      let cases =
        Array.map
          (fun (case, dbg, annot) ->
            let case, case_ty = expr env ~tail case in
            ty := join !ty case_ty;
            case, dbg, annot)
          cases
      in
      ( Cswitch (scrutinee, index, cases, dbg),
        Option.bind scrutinee_ty (fun _ -> !ty) )
    | Ccatch (flag, handlers, body) ->
      let env =
        { env with
          handlers =
            List.fold_left
              (fun acc (handler : Cmm.static_handler) ->
                Static_label.Map.add handler.label
                  (List.map snd handler.params)
                  acc)
              env.handlers handlers
        }
      in
      let body, body_ty = expr env ~tail body in
      let ty = ref body_ty in
      let handlers =
        List.map
          (fun (handler : Cmm.static_handler) ->
            let body, handler_ty =
              expr (bind_params env handler.params) ~tail handler.body
            in
            ty := join !ty handler_ty;
            { handler with body })
          handlers
      in
      Ccatch (flag, handlers, body), !ty
    | Cexit (label, args, traps) ->
      let args = List.map (expr env ~tail:false) args in
      let expected =
        match label with
        | Return_lbl -> Some [env.return_type]
        | Lbl label -> Static_label.Map.find_opt label env.handlers
      in
      let args =
        match expected with
        | Some expected when List.compare_lengths expected args = 0 ->
          List.map2 (fun expected arg -> cast ~expected arg) expected args
        | Some _ | None -> List.map fst args
      in
      Cexit (label, args, traps), None
    | Cinvalid _ -> e, None

  let fundecl (fundecl : Cmm.fundecl) =
    let env =
      bind_params
        { vars = Backend_var.Map.empty;
          handlers = Static_label.Map.empty;
          return_type = fundecl.fun_ret_type
        }
        fundecl.fun_args
    in
    let fun_body, _ = expr env ~tail:true fundecl.fun_body in
    { fundecl with fun_body }
end

let refine_casts = Cast_refinement.fundecl

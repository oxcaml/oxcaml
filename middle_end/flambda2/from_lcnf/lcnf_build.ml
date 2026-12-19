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

module Acc = Lcnf_acc
module G = Lcnf_globals
module E = Lcnf_env
module KS = Flambda_kind.With_subkind
module P = Flambda_primitive
module RE = Flambda2_simplify.Rebuilt_expr

let are_rebuilding = Are_rebuilding_terms.are_rebuilding

let zero_of_ty (t : G.t) (ty : Lcnf.ty) =
  match ty with
  | Object | Tobject | Tagged | Erased | Void -> G.tagged_int t 0
  | Uint8 | Uint16 | Uint32 ->
    Simple.const (Reg_width_const.naked_immediate (G.target_int t 0))
  | Uint64 -> Simple.const (Reg_width_const.naked_int64 0L)
  | Usize ->
    Simple.const
      (Reg_width_const.naked_nativeint
         (Targetint_32_64.zero (G.machine_width t)))
  | Float ->
    Simple.const
      (Reg_width_const.naked_float Numeric_types.Float_by_bit_pattern.zero)
  | Float32 ->
    Simple.const
      (Reg_width_const.naked_float32 Numeric_types.Float32_by_bit_pattern.zero)

let literal acc (t : G.t) (lit : Lcnf.lit) =
  match lit with
  | Nat n -> Option.map (G.tagged_int t) (Lcnf_types.small_nat n)
  | Str s -> Some (Simple.symbol (Acc.string_symbol acc s))
  | Bytes _ -> None
  | U8 n | U16 n | U32 n ->
    Some (Simple.const (Reg_width_const.naked_immediate (G.target_int t n)))
  | U64 n -> Some (Simple.const (Reg_width_const.naked_int64 n))
  | Usize_lit n ->
    Some
      (Simple.const
         (Reg_width_const.naked_nativeint
            (Targetint_32_64.of_int64 (G.machine_width t) n)))
  | F64 bits ->
    Some
      (Simple.const
         (Reg_width_const.naked_float
            (Numeric_types.Float_by_bit_pattern.of_bits bits)))
  | F32 bits ->
    Some
      (Simple.const
         (Reg_width_const.naked_float32
            (Numeric_types.Float32_by_bit_pattern.of_bits bits)))

(* The size of the code of the functions is not counted, as in
   [Fexpr_to_flambda]. *)
let cost_metrics_of_set_of_closures set =
  let slot_size_of_code_ids =
    Function_slot.Map.fold
      (fun function_slot
           (code_id : Function_declarations.code_id_in_function_declaration)
           sizes ->
        match code_id with
        | Code_id { code_id; only_full_applications = _ } ->
          Code_id.Map.add code_id (Function_slot.size function_slot) sizes
        | Deleted _ -> sizes)
      (Function_declarations.funs (Set_of_closures.function_decls set))
      Code_id.Map.empty
  in
  Cost_metrics.set_of_closures set ~find_code_characteristics:(fun code_id ->
      { cost_metrics = Cost_metrics.zero;
        function_slot_size = Code_id.Map.find code_id slot_size_of_code_ids
      })

let cost_metrics_of_named (t : G.t) (named : Flambda.Named.t) =
  match named with
  | Simple simple -> Cost_metrics.from_size (Code_size.simple simple)
  | Prim (prim, _) ->
    Cost_metrics.from_size
      (Code_size.prim ~machine_width:(G.machine_width t) prim)
  | Set_of_closures (set, _) -> cost_metrics_of_set_of_closures set
  | Static_consts _ ->
    (* Only the size of the code inside closures matters, and closures cannot
       contain static constants. *)
    Cost_metrics.zero
  | Rec_info _ -> Cost_metrics.zero

let create_let t bound named ~body =
  RE.create_let are_rebuilding bound (Or_null.this named) ~body
    ~free_names_of_defining_expr:(Flambda.Named.free_names named)
    ~cost_metrics_of_defining_expr:(cost_metrics_of_named t named)

let bind_prim t (env : E.t) name prim ~(body : Simple.t -> RE.t) =
  let var = Variable.create name (P.result_kind' prim) in
  let bound =
    Bound_pattern.singleton
      (Bound_var.create var Flambda_debug_uid.none Name_mode.normal)
  in
  let body = body (Simple.var var) in
  create_let t bound (Flambda.Named.create_prim prim (E.dbg env)) ~body

let create_static_let t patterns static_consts ~body =
  create_let t
    (Bound_pattern.static (Bound_static.create patterns))
    (Flambda.Named.create_static_consts
       (Flambda.Static_const_group.create static_consts))
    ~body

let static_block ~dbg fields =
  Flambda.Static_const_or_code.create_static_const
    (Static_const.block Tag.Scannable.zero Immutable Value_only
       (List.map (fun field -> Simple.With_debuginfo.create field dbg) fields))

let apply_cont env cont args =
  RE.create_apply_cont ~is_cold:false
    (Flambda.Apply_cont.create cont ~args ~dbg:(E.dbg env))

let let_cont cont params ~handler ~body =
  let handler =
    RE.Continuation_handler.create
      (Bound_parameters.create params)
      ~handler ~is_exn_handler:false
  in
  RE.create_non_recursive_let_cont are_rebuilding cont handler ~body

let fresh_param name kind =
  let var = Variable.create name (KS.kind kind) in
  var, Bound_parameter.create var kind Flambda_debug_uid.none

let bind_params t env (params : Lcnf.binder list) =
  let env, bound =
    List.fold_left
      (fun (env, bound) (param : Lcnf.binder) ->
        if Lcnf.ty_is_void param.ty
        then E.add_var env param (G.tagged_int t 0), bound
        else
          let var, bound_param =
            fresh_param param.hint (Lcnf_types.kind_of_ty param.ty)
          in
          E.add_var env param (Simple.var var), bound_param :: bound)
      (env, []) params
  in
  env, List.rev bound

let heap (env : E.t) =
  Alloc_mode.For_allocations.heap ~alloc_region:(E.alloc_region env)

let bind_boxed t env (ty : Lcnf.ty) simple ~body =
  let box boxable =
    bind_prim t env "boxed"
      (Unary (Box_number (boxable, heap env), simple))
      ~body
  in
  match ty with
  | Object | Tobject | Tagged | Erased | Void -> body simple
  | Uint8 | Uint16 | Uint32 ->
    bind_prim t env "tagged" (Unary (Tag_immediate, simple)) ~body
  | Uint64 -> box Naked_int64
  | Usize -> box Naked_nativeint
  | Float -> box Naked_float
  | Float32 -> box Naked_float32

let bind_unboxed t env (ty : Lcnf.ty) simple ~body =
  let unbox boxable =
    bind_prim t env "unboxed" (Unary (Unbox_number boxable, simple)) ~body
  in
  match ty with
  | Object | Tobject | Tagged | Erased | Void -> body simple
  | Uint8 | Uint16 | Uint32 ->
    bind_prim t env "untagged" (Unary (Untag_immediate, simple)) ~body
  | Uint64 -> unbox Naked_int64
  | Usize -> unbox Naked_nativeint
  | Float -> unbox Naked_float
  | Float32 -> unbox Naked_float32

let block_load t ?(ctor : Lcnf_ctor.t option) ~field block : P.t =
  let values : P.Block_access_kind.t =
    Values { tag = Unknown; size = Unknown; field_kind = Any_value }
  in
  let kind : P.Block_access_kind.t =
    match
      Option.bind ctor (fun (ctor : Lcnf_ctor.t) ->
          Option.map (fun shape -> ctor, shape) (Lcnf_ctor.mixed_shape ctor))
    with
    | None -> values
    | Some (ctor, shape) ->
      Mixed
        { tag = Known (Tag.Scannable.create_exn (Lcnf_ctor.tag ctor));
          size = Unknown;
          field_kind = Value_prefix Any_value;
          shape
        }
  in
  Unary
    (Block_load { kind; mut = Immutable; field = G.target_int t field }, block)

let cell_access : P.Block_access_kind.t =
  Values { tag = Unknown; size = Unknown; field_kind = Any_value }

let cell_load (t : G.t) ~index cells : P.t =
  Unary
    ( Block_load
        { kind = cell_access; mut = Mutable; field = G.target_int t index },
      cells )

let cell_store_if_unset (t : G.t) ~index cells ~unset value : P.t =
  Quaternary
    ( Atomic_compare_and_set
        (Field_index, Any_value, Alloc_mode.For_assignments.heap),
      cells,
      G.tagged_int t index,
      unset,
      value )

let unboxed_load t (ctor : Lcnf_ctor.t) ~field ~(ty : Lcnf.ty) block :
    P.t option =
  Option.map
    (fun shape : P.t ->
      Unary
        ( Block_load
            { kind =
                Mixed
                  { tag = Known (Tag.Scannable.create_exn (Lcnf_ctor.tag ctor));
                    size = Unknown;
                    field_kind = Flat_suffix (Lcnf_types.flat_suffix_element ty);
                    shape
                  };
              mut = Immutable;
              field = G.target_int t field
            },
          block ))
    (Lcnf_ctor.mixed_shape ctor)

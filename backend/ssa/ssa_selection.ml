(******************************************************************************
 *                                  OxCaml                                    *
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

open! Int_replace_polymorphic_compare

[@@@ocaml.warning "+a-40-41-42"]

(** Instruction selection: lowers the [Cmm_op.t] instructions of an
    {!Ssa.Unselected} graph to the [Operation.t] ones of an {!Ssa.Selected}
    graph.

    The lowering is that of {!Cfg_selectgen}: each [Cmm] operation is presented
    to [Cfg_selectgen.select_operation] as a [Cmm] expression whose operands are
    the expression trees of the [Cmm] operations and constants folded into it,
    or variables standing for the operands' values. The operands that the
    selected instruction does not absorb are then emitted the way
    [Cfg_selectgen.emit_expr] emits them.

    So that both pipelines select the same instructions (which [Cfg_compare]
    checks), an operand is folded into its user exactly when [Cfg_selectgen]
    would see it as a subexpression whose evaluation [Select_utils.emit_parts]
    defers to the user, that is, when it is:
    - a [Cmm] operation or constant with a single result, used once, by a
      [Cmm_operation] of the same block;
    - unnamed: named values come from [Cmm] let-bindings, which [Cfg_selectgen]
      does not look through;
    - simple, according to [Cfg_selectgen.is_simple_expr], operands included;
    - allowed to be evaluated after the instructions between it and its user,
      according to [Select_utils.may_defer_evaluation].

    A [Cmm] operand can also be a let-expression, which [Cfg_selectgen]
    evaluates as part of the operand. The graph does not tell where such lets
    were, so [Ssa_of_cmm] records them in [cmm_lets]; the operations they bind
    are folded along with the operand they occur in, as [Clet]s of its tree.

    A folded operation is skipped where it is defined, and selected and emitted
    (if not absorbed) as part of its user. *)

module SU = Select_utils
module EC = SU.Effect_and_coeffect
module V = Backend_var
module VP = Backend_var.With_provenance
module Sel = Cfg_selectgen.Make (Cfg_selection)

let select_constant (const : Ssa.Cmm_constant.t) : Operation.t =
  match const with
  | Int n -> SU.make_const_int (Nativeint.of_int n)
  | Natint n -> SU.make_const_int n
  | Float32 n -> SU.make_const_float32 n
  | Float n -> SU.make_const_float (Int64.bits_of_float n)
  | Vec128 bits -> SU.make_const_vec128 bits
  | Vec256 bits -> Const_vec256 bits
  | Vec512 bits -> Const_vec512 bits
  | Mask bits -> Const_mask bits
  | Symbol sym -> SU.make_const_symbol sym

let select_condition (condition : Ssa.Cmm_op.condition) : Operation.t =
  match condition with
  | Int_comparison cmp -> Intop (Icomp cmp)
  | Int_comparison_imm (cmp, n) -> Intop_imm (Icomp cmp, n)
  | Float_comparison (width, cmp) -> Floatop (width, Icompf cmp)
  | Is_odd -> Intop_imm (Iand, 1)

(* The selection of the operations that are not part of expression trees. *)
let translate_op (op : Ssa.Cmm_op.t) : Operation.t =
  match op with
  | Constant const -> select_constant const
  | Condition condition -> select_condition condition
  | Name_for_debugger { ident; which_parameter; provenance } ->
    Name_for_debugger { ident; which_parameter; provenance; regs = [||] }
  | Operation cmm_op ->
    Misc.fatal_errorf
      "Ssa_selection: %s can only be selected along with its operands"
      (Printcmm.operation Debuginfo.none cmm_op)

module R =
  Ssa_reducer.Make (Ssa.Unselected) (Ssa.Selected)
    (struct
      let translate_op = translate_op
    end)

open! Ssa.Unselected.Export
open R

type op_data = finished Instruction.op_data

type value = finished Value.t

type cmm_lets =
  (finished, finished Instruction.Id.t list option) Instruction.Id.Tbl.t

module Folding : sig
  type t

  val compute : finished Ssa.Unselected.graph -> cmm_lets -> t

  (** Whether [op] is folded into the expression tree of its user. *)
  val is_folded : t -> op_data -> bool

  (** The let-bound operations to wrap around the tree of a folded [op],
      outermost first. *)
  val lets : t -> op_data -> op_data list

  (** Whether [op] is bound by one of these lets. *)
  val is_let : t -> op_data -> bool
end = struct
  type t =
    { folded : (finished, op_data list) Instruction.Id.Tbl.t;
      lets : (finished, unit) Instruction.Id.Tbl.t
    }

  let is_folded t (op : op_data) =
    Option.is_some (Instruction.Id.Tbl.find_opt t.folded op.id)

  let lets t (op : op_data) =
    Option.value (Instruction.Id.Tbl.find_opt t.folded op.id) ~default:[]

  let is_let t (op : op_data) =
    Option.is_some (Instruction.Id.Tbl.find_opt t.lets op.id)

  (* [Cfg_selectgen]'s judgements about an expression are those about its root
     operation combined with those about its operands, so we ask about a [Cmm]
     operation applied to placeholder operands, which are simple and pure. *)
  let cmm_expression_of_operation (cmm_op : Cmm.operation) (op : op_data) :
      Cmm.expression =
    Cop
      ( cmm_op,
        Array.to_list (Array.map (fun _ : Cmm.expression -> Ctuple []) op.args),
        op.dbg )

  let operation_is_simple (op : op_data) =
    match op.op with
    | Constant _ -> true
    | Operation cmm_op ->
      Sel.is_simple_expr (cmm_expression_of_operation cmm_op op)
    | Condition _ | Name_for_debugger _ -> false

  (* The (co)effects of an operation, not counting those of its operands. *)
  let operation_effects (op : op_data) =
    match op.op with
    | Operation cmm_op -> Sel.effects_of (cmm_expression_of_operation cmm_op op)
    | Constant _ -> EC.none
    | Condition _ | Name_for_debugger _ -> EC.arbitrary

  (* The instructions that are not part of expression trees: conditions are
     pure, and markers have no effect. *)
  let instruction_effects (instr : finished Instruction.t) =
    match instr with
    | Op ({ op = Operation _ | Constant _; _ } as op) -> operation_effects op
    | Op { op = Condition _ | Name_for_debugger _; _ }
    | Push_trap _ | Pop_trap _ ->
      if Instruction.has_side_effect instr then EC.arbitrary else EC.none

  let is_cmm (op : op_data) =
    match op.op with
    | Operation _ | Constant _ -> true
    | Condition _ | Name_for_debugger _ -> false

  let compute_block t (cmm_lets : cmm_lets) (block : finished Block.t) =
    let body = Block.body block in
    (* The operations of [body], and for each operand of an [Operation] in
       [body], the index of (one of) its users. *)
    let ops = Instruction.Id.Tbl.create 16 in
    let user_index = Instruction.Id.Tbl.create 16 in
    Array.iteri
      (fun index (instr : finished Instruction.t) ->
        match instr with
        | Op op -> (
          Instruction.Id.Tbl.replace ops op.id op;
          match op.op with
          | Operation _ ->
            Array.iter
              (fun (arg : value) ->
                match arg with
                | Res (operand, _) ->
                  Instruction.Id.Tbl.replace user_index operand.id index
                | Block_param _ -> ())
              op.args
          | Constant _ | Condition _ | Name_for_debugger _ -> ())
        | Push_trap _ | Pop_trap _ -> ())
      body;
    (* The (co)effects of the expressions of the operations, including the
       operations folded into them. *)
    let expression_effects = Instruction.Id.Tbl.create 16 in
    let operand_is_simple (arg : value) =
      Option.is_some (Value.name arg)
      ||
      match arg with
      | Res (operand, _) -> is_folded t operand
      | Block_param _ ->
        (* An unnamed block parameter holds the result of a call or of a
           control-flow construct, which are not simple. *)
        false
    in
    let is_simple (op : op_data) =
      is_cmm op
      && Array.length op.typ = 1
      && operation_is_simple op
      && Array.for_all operand_is_simple op.args
    in
    (* The lets around [op], if they are simple and in [body]. *)
    let simple_lets (op : op_data) =
      match Instruction.Id.Tbl.find_opt cmm_lets op.id with
      | None -> Some []
      | Some None -> None
      | Some (Some ids) ->
        List.fold_right
          (fun id lets ->
            match lets, Instruction.Id.Tbl.find_opt ops id with
            | Some lets, Some let_op when is_simple let_op ->
              Some (let_op :: lets)
            | (None | Some _), _ -> None)
          ids (Some [])
    in
    let effects_of id =
      Option.value
        (Instruction.Id.Tbl.find_opt expression_effects id)
        ~default:EC.arbitrary
    in
    Array.iteri
      (fun index (instr : finished Instruction.t) ->
        match instr with
        | Op op when is_cmm op -> (
          let effects =
            Array.fold_left
              (fun effects (arg : value) ->
                match arg with
                | Res (operand, _) when is_folded t operand ->
                  EC.join effects (effects_of operand.id)
                | Res _ | Block_param _ -> effects)
              (operation_effects op) op.args
          in
          Instruction.Id.Tbl.replace expression_effects op.id effects;
          match
            Instruction.Id.Tbl.find_opt user_index op.id, simple_lets op
          with
          | Some user, Some lets
            when Option.is_none op.name
                 && Instruction.usage_count op = 1
                 && is_simple op ->
            let effects =
              List.fold_left
                (fun effects (let_op : op_data) ->
                  EC.join effects (effects_of let_op.id))
                effects lets
            in
            let effects_after = ref EC.none in
            for between = index + 1 to user - 1 do
              effects_after
                := EC.join !effects_after (instruction_effects body.(between))
            done;
            if SU.may_defer_evaluation effects ~effects_after:!effects_after
            then begin
              Instruction.Id.Tbl.replace t.folded op.id lets;
              List.iter
                (fun (let_op : op_data) ->
                  Instruction.Id.Tbl.replace t.lets let_op.id ())
                lets;
              Instruction.Id.Tbl.replace expression_effects op.id effects
            end
          | (Some _ | None), (Some _ | None) -> ())
        | Op _ | Push_trap _ | Pop_trap _ -> ())
      body

  let compute graph cmm_lets =
    let t =
      { folded = Instruction.Id.Tbl.create 64;
        lets = Instruction.Id.Tbl.create 16
      }
    in
    List.iter (compute_block t cmm_lets) (Ssa.Unselected.blocks graph);
    t
end

module Selection (Hints : sig
  val cmm_lets : cmm_lets
end) : Reducer = struct
  open! Context
  include Default_reducer

  type t =
    { ctx : Context.t;
      folding : Folding.t;
      (* The variables that stand for the values of the leaves of expression
         trees, in both directions. *)
      op_result_vars : (finished, V.t array) Instruction.Id.Tbl.t;
      block_param_vars : V.t array Block.Tbl.t;
      leaf_values : value V.Tbl.t;
      (* The output values of the variables bound by the lets emitted so far. *)
      let_values : out Out.Value.t array V.Tbl.t
    }

  let create ctx =
    { ctx;
      folding = Folding.compute (in_graph ctx) Hints.cmm_lets;
      op_result_vars = Instruction.Id.Tbl.create 64;
      block_param_vars = Block.Tbl.create 16;
      leaf_values = V.Tbl.create 64;
      let_values = V.Tbl.create 16
    }

  let fresh_vars n = Array.init n (fun _ -> V.create_local "operand")

  let op_result_var t (op : op_data) index =
    let vars =
      match Instruction.Id.Tbl.find_opt t.op_result_vars op.id with
      | Some vars -> vars
      | None ->
        let vars = fresh_vars (Array.length op.typ) in
        Instruction.Id.Tbl.replace t.op_result_vars op.id vars;
        vars
    in
    vars.(index)

  let leaf_var t (value : value) : V.t =
    let var =
      match value with
      | Res (op, index) -> op_result_var t op index
      | Block_param (block, index) ->
        let vars =
          match Block.Tbl.find_opt t.block_param_vars block with
          | Some vars -> vars
          | None ->
            let vars = fresh_vars (Array.length (Block.params block)) in
            Block.Tbl.replace t.block_param_vars block vars;
            vars
        in
        vars.(index)
    in
    V.Tbl.replace t.leaf_values var value;
    var

  let leaf_value t (var : V.t) : value =
    match V.Tbl.find_opt t.leaf_values var with
    | Some value -> value
    | None -> Misc.fatal_errorf "Ssa_selection: unbound variable %a" V.print var

  (* The expression tree [Cfg_selectgen] sees for the [Cmm] operation or
     constant [op]. *)
  let rec tree t (op : op_data) : Cmm.expression =
    match op.op with
    | Constant const -> Ssa.Cmm_constant.to_expression const op.dbg
    | Operation cmm_op ->
      Cop (cmm_op, Array.to_list (Array.map (operand t) op.args), op.dbg)
    | Condition _ | Name_for_debugger _ ->
      Misc.fatal_error "Ssa_selection: operation is not part of a tree"

  and operand t (value : value) : Cmm.expression =
    match value with
    | Res (op, 0) when Folding.is_folded t.folding op ->
      List.fold_right
        (fun (let_op : op_data) body : Cmm.expression ->
          Clet (VP.create (op_result_var t let_op 0), tree t let_op, body))
        (Folding.lets t.folding op)
        (tree t op)
    | Res _ | Block_param _ -> Cvar (leaf_var t value)

  let emit_selected t c (op : Operation.t) dbg typ args =
    Cursor.emit_op t.ctx c op dbg typ args

  let emit_constant t c (const : Ssa.Cmm_constant.t) dbg =
    emit_selected t c (select_constant const) dbg
      (Ssa.Cmm_constant.machtype const)
      [||]

  let size_of_expression t expr =
    SU.size_expr_with expr ~size_of_var:(fun var ->
        SU.size_component (Value.typ (leaf_value t var)))

  (* Emit [expr], an expression made of the trees and leaf variables above and
     whatever [Cfg_selectgen.select_operation] builds from them, like
     [Cfg_selectgen.emit_expr] does. *)
  let rec emit_expression t c (expr : Cmm.expression) : out Out.Value.t array =
    match expr with
    | Cvar var -> (
      match V.Tbl.find_opt t.let_values var with
      | Some values -> values
      | None -> [| map_value t.ctx (leaf_value t var) |])
    | Clet (var, defining_expr, body) ->
      V.Tbl.replace t.let_values (VP.var var)
        (emit_expression t c defining_expr);
      emit_expression t c body
    | Ctuple exprs -> emit_tuple t c exprs
    | Cop (op, args, dbg) -> emit_operation t c op args dbg
    | Cconst_int (n, dbg) -> emit_constant t c (Int n) dbg
    | Cconst_natint (n, dbg) -> emit_constant t c (Natint n) dbg
    | Cconst_float32 (n, dbg) -> emit_constant t c (Float32 n) dbg
    | Cconst_float (n, dbg) -> emit_constant t c (Float n) dbg
    | Cconst_vec128 (bits, dbg) -> emit_constant t c (Vec128 bits) dbg
    | Cconst_vec256 (bits, dbg) -> emit_constant t c (Vec256 bits) dbg
    | Cconst_vec512 (bits, dbg) -> emit_constant t c (Vec512 bits) dbg
    | Cconst_mask (bits, dbg) -> emit_constant t c (Mask bits) dbg
    | Cconst_symbol (sym, dbg) -> emit_constant t c (Symbol sym) dbg
    | Cphantom_let _ | Cname_for_debugger _ | Csequence _ | Cifthenelse _
    | Cswitch _ | Ccatch _ | Cexit _ | Cinvalid _ ->
      Misc.fatal_errorf "Ssa_selection: unexpected expression %a"
        Printcmm.expression expr

  (* Right to left, like [Cfg_selectgen.emit_tuple]. *)
  and emit_tuple t c exprs =
    let rec emit_list : Cmm.expression list -> out Out.Value.t array list =
      function
      | [] -> []
      | expr :: rest ->
        let values_rest = emit_list rest in
        let values = emit_expression t c expr in
        values :: values_rest
    in
    Array.concat (emit_list exprs)

  and emit_operation t c (op : Cmm.operation) args dbg =
    let typ = SU.oper_result_type op in
    match[@warning "-fragile-match"]
      Sel.select_operation op args dbg ~label_after:Label.none
    with
    | Basic (Op (Alloc { bytes = _; mode; dbginfo = [placeholder] })), fields ->
      let bytes =
        List.fold_left
          (fun acc field -> acc + size_of_expression t field)
          0 fields
      in
      let alloc_words = (bytes + Arch.size_addr - 1) / Arch.size_addr in
      let alloc : Operation.t =
        Alloc
          { bytes = alloc_words * Arch.size_addr;
            dbginfo = [{ placeholder with alloc_words; alloc_dbg = dbg }];
            mode
          }
      in
      let block = (emit_selected t c alloc dbg Cmm.typ_val [||]).(0) in
      emit_stores t c dbg fields block;
      [| block |]
    | Basic (Op (Alloc _)), _ ->
      Misc.fatal_error "Ssa_selection: Alloc is expected to have one dbginfo"
    | Basic (Op op), args -> emit_selected t c op dbg typ (emit_tuple t c args)
    | ( ( Terminator _
        | Basic
            ( Reloadretaddr | Prologue | Epilogue | Pushtrap _ | Poptrap _
            | Stack_check _ ) ),
        _ ) ->
      Misc.fatal_errorf "Ssa_selection: %s is not selected as an operation"
        (Printcmm.operation dbg op)

  (* Initialize the fields of a freshly allocated block, like
     [Cfg_selectgen.emit_stores]. *)
  and emit_stores t c dbg (fields : Cmm.expression list) block =
    let byte_offset = ref (-Arch.size_int) in
    let addressing_mode =
      ref (Arch.offset_addressing Arch.identity_addressing !byte_offset)
    in
    let base = ref block in
    let reset_addressing () =
      assert (!byte_offset > 0);
      let offset =
        emit_selected t c
          (SU.make_const_int (Nativeint.of_int !byte_offset))
          dbg Cmm.typ_int [||]
      in
      base
        := (emit_selected t c (Intop Iadd) dbg Cmm.typ_addr
              (Array.append [| !base |] offset)).(0);
      byte_offset := 0;
      addressing_mode := Arch.identity_addressing
    in
    let advance bytes =
      byte_offset := !byte_offset + bytes;
      match Cfg_selection.is_offset_out_of_range !byte_offset with
      | Within_range ->
        addressing_mode := Arch.offset_addressing !addressing_mode bytes
      | Out_of_range -> reset_addressing ()
    in
    let emit_store (op : Operation.t) values =
      let (_ : out Out.Value.t array) =
        emit_selected t c op dbg [||] (Array.append values [| !base |])
      in
      ()
    in
    let is_store (op : Operation.t) =
      match[@warning "-fragile-match"] op with Store _ -> true | _ -> false
    in
    List.iter
      (fun field ->
        match
          Cfg_selection.select_store ~is_assign:false !addressing_mode field
        with
        | Rewritten (op, rewritten_field) when not (is_store op) ->
          emit_store op (emit_expression t c rewritten_field);
          advance (size_of_expression t field)
        | (Rewritten _ | Use_default | Maybe_out_of_range) as result ->
          let field =
            match result with
            | Rewritten (_, rewritten_field) -> rewritten_field
            | Use_default | Maybe_out_of_range -> field
          in
          Array.iter
            (fun (value : out Out.Value.t) ->
              let typ = Out.Value.typ value in
              let chunk = SU.chunk_of_machtype_component typ in
              emit_store (Store (chunk, !addressing_mode, false)) [| value |];
              advance (SU.size_component typ))
            (emit_expression t c field))
      fields

  let visit_instruction t (block : finished Block.t) ~instr_index =
    match (Block.body block).(instr_index) with
    | Op ({ op = Operation _ | Constant _; _ } as op) ->
      if Folding.is_folded t.folding op || Folding.is_let t.folding op
      then Skip
      else Reduce (fun c -> emit_expression t c (tree t op))
    | Op { op = Condition _ | Name_for_debugger _; _ }
    | Push_trap _ | Pop_trap _ ->
      Unchanged
end

let run ~ppf_dump ~keep_unused_ops ~cmm_lets ssa =
  let module Runner = Make_run (Selection (struct
    let cmm_lets = cmm_lets
  end))
  in
  Runner.run ~ppf_dump ~keep_unused_ops ssa

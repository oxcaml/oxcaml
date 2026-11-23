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

(** Framework for SSA-to-SSA transformations.

    A reducer is a module matching {!Reducer}. {!Make_run} turns one into a
    pass: [run] rebuilds the input graph into a fresh output graph, visiting
    blocks in dominators-first order (one output block per input block) and
    dropping block parameters that turned out unused. At each instruction and
    terminator the reducer's hooks may take over; where they defer, the
    framework applies its default translation (below).

    The per-run state (the two graphs and the input->output reference maps)
    lives in [Context.t]. The context is built once and passed to the reducer's
    [create], which produces the reducer's own state — holding whatever the
    reducer needs, such as some analysis result and the context itself; that
    state is then threaded to every hook. [Context] is a plain (non-recursive)
    module so that a reducer's calls into it ([Cursor.emit_op] / [map_value] /
    ...) inline. To route a reducer's own op emissions back through its
    [emit_op] hook without a recursive module, [Context.t] stores that hook
    (which reaches the reducer state through a forward reference, since the
    reducer is built from the context); the only non-inlined step is then the
    indirect call back into the reducer.

    Two layered hooks:
    - [visit_instruction] / [visit_terminator]: intercept the walk over the
      input. Return [Reduce] to handle the instruction or terminator, or
      [Unchanged] to let the framework apply its default translation.
    - [emit_op] / [finish_block]: intercept what is emitted into the output —
      every op and every block terminator, whether from the framework's default
      translation or from a reducer's replacement.

    [visit_instruction] can also return [Move_to target], to have an [Op]
    emitted (with its default translation) at the start of a block strictly
    dominated by its own, rather than in place (e.g. to sink code).

    Default translation, applied when [visit_*] returns [Unchanged]:
    - Op args and block-param uses are mapped from the input to the output via
      [map_value]; block references via [map_block].
    - The terminator is translated by [map_terminator] (exposed on the
      [Context]): its values and blocks are mapped, and a [Continue (Goto _)]'s
      args feeding params that were dropped from the target block's parameter
      list are dropped to match.

    Unused instruction and unreachable block or exception handler cleanup
    happens in [Ssa.finish_graph], not here.

    [keep_unused_ops] disables removing unused operations and parameters, used
    before [Cfg_compare]. *)

open! Ssa.Export

(** [Context.Cursor.emit_op] is mutually recursive with the reducer's [emit_op]
    hook. Since recursive modules currently stop inlining, we instead cut the
    cycle at the point of the reducer calling into the context, so that the
    actual implementation can be inlined into the main loop in [run].

    [out] is really [under_construction]; in the interface it is kept abstract
    so a reducer can only extend the output through the [Cursor] operations
    (which route through the [emit_op] hook), not via the raw [Ssa] builder. *)
module Context = struct
  type out = under_construction

  type t =
    { in_graph : finished Ssa.graph;
      out_graph : under_construction Ssa.graph;
      block_map : under_construction Block.t Block.Tbl.t;
      (* Output value(s) for each input [Op], indexed by its id. *)
      op_map :
        (finished, under_construction Value.t array) Instruction.Id.Tbl.t;
      (* Per input block, indexed by the original param index: the output value
         of a kept param, or [Omitted_since_unused] for a dropped param. *)
      block_param_values : under_construction Terminator.arg array Block.Tbl.t;
      emit_op :
        Ssa.Cursor.t ->
        op:Ssa.op ->
        dbg:Debuginfo.t ->
        typ:Cmm.machtype ->
        args:under_construction Value.t array ->
        under_construction Value.t array
    }

  type context = t

  module Cursor = struct
    include Ssa.Cursor

    let emit_op (ctx : context) c op dbg typ args =
      ctx.emit_op c ~op ~dbg ~typ ~args
  end

  let in_graph t = t.in_graph

  let out_graph t = t.out_graph

  let map_block t (old : finished Block.t) : under_construction Block.t =
    Block.Tbl.find t.block_map old

  let map_value t (value : finished Value.t) : under_construction Value.t =
    match value with
    | Res ({ id; _ }, i) -> (Instruction.Id.Tbl.find t.op_map id).(i)
    | Block_param (block, i) -> (
      match (Block.Tbl.find t.block_param_values block).(i) with
      | Terminator.Arg value -> value
      | Terminator.Omitted_since_unused ->
        Misc.fatal_errorf
          "Ssa_reducer.Context.map_value: removed block param %a.%d is live"
          Block.print_id block i)

  let map_values t (args : finished Value.t array) : out Value.t array =
    Array.map (map_value t) args

  let map_args t (args : finished Terminator.arg array) :
      out Terminator.arg array =
    Array.map
      (function
        | Terminator.Arg value -> Terminator.Arg (map_value t value)
        | Terminator.Omitted_since_unused -> Terminator.Omitted_since_unused)
      args

  let map_continuation t (cont : finished Ssa.continuation) :
      out Ssa.continuation =
    match cont with
    | Goto b -> Goto (map_block t b)
    | Return -> Return
    | Raise k -> Raise k
    | Unreachable -> Unreachable

  let map_terminator t (term : finished Terminator.t) : out Terminator.t =
    match term with
    | Continue { continuation = Goto goto; args } ->
      (* Drop the args going to dropped target params. *)
      let param_values = Block.Tbl.find t.block_param_values goto in
      let mapped_args =
        args
        |> Misc.Stdlib.Array.filteri (fun i _ ->
            match param_values.(i) with
            | Terminator.Arg _ -> true
            | Terminator.Omitted_since_unused -> false)
        |> map_args t
      in
      Continue { continuation = Goto (map_block t goto); args = mapped_args }
    | Continue
        { continuation = (Return | Raise _ | Unreachable) as continuation;
          args
        } ->
      Continue
        { continuation = map_continuation t continuation;
          args = map_args t args
        }
    | Switch { index; targets } ->
      let map_successor ({ target; fdo_annotation } : _ Terminator.successor) :
          _ Terminator.successor =
        { target = map_block t target; fdo_annotation }
      in
      Switch
        { index = map_value t index; targets = Array.map map_successor targets }
    | Call { op; args; continuation; may_raise; nontail } ->
      Call
        { op;
          args = map_values t args;
          continuation = map_continuation t continuation;
          may_raise;
          nontail
        }
    | Invalid { message; args; continuation } ->
      Invalid
        { message;
          args = map_values t args;
          continuation = Option.map (map_block t) continuation
        }
end

type 'a reduction =
  | Unchanged
  | Reduce of (Context.Cursor.t -> 'a)
  | Move_to of finished Block.t

module type Reducer = sig
  type t

  val create : Context.t -> t

  val visit_instruction :
    t ->
    finished Block.t ->
    instr_index:int ->
    Context.out Value.t array reduction

  val visit_terminator :
    t -> finished Block.t -> (Debuginfo.t * Context.out Terminator.t) reduction

  val emit_op :
    t ->
    op:Ssa.op ->
    dbg:Debuginfo.t ->
    typ:Cmm.machtype ->
    args:Context.out Value.t array ->
    Context.out Value.t array reduction

  val finish_block :
    t ->
    dbg:Debuginfo.t ->
    Context.out Terminator.t ->
    (Debuginfo.t * Context.out Terminator.t) reduction
end

module Default_reducer = struct
  type t = Context.t

  let create ctx = ctx

  let visit_instruction _ (_ : finished Block.t) ~instr_index:(_ : int) =
    Unchanged

  let visit_terminator _ (_ : finished Block.t) = Unchanged

  let emit_op _ ~op:(_ : Ssa.op) ~dbg:(_ : Debuginfo.t) ~typ:(_ : Cmm.machtype)
      ~args:(_ : Context.out Value.t array) =
    Unchanged

  let finish_block _ ~dbg:(_ : Debuginfo.t) (_ : Context.out Terminator.t) =
    Unchanged
end

module Combine (A : Reducer) (B : Reducer) : Reducer = struct
  (* Each sub-reducer keeps its own state; both are built from the same context,
     so emissions from either still route through the combined chain. *)
  type t = A.t * B.t

  let create ctx = A.create ctx, B.create ctx

  let visit_instruction (a, b) block ~instr_index =
    match A.visit_instruction a block ~instr_index with
    | Unchanged -> B.visit_instruction b block ~instr_index
    | (Reduce _ | Move_to _) as r -> r

  let visit_terminator (a, b) block =
    match A.visit_terminator a block with
    | Unchanged -> B.visit_terminator b block
    | (Reduce _ | Move_to _) as r -> r

  let emit_op (a, b) ~op ~dbg ~typ ~args =
    match A.emit_op a ~op ~dbg ~typ ~args with
    | Unchanged -> B.emit_op b ~op ~dbg ~typ ~args
    | (Reduce _ | Move_to _) as r -> r

  let finish_block (a, b) ~dbg t =
    match A.finish_block a ~dbg t with
    | Unchanged -> B.finish_block b ~dbg t
    | (Reduce _ | Move_to _) as r -> r
end

module Make_run (R : Reducer) = struct
  type t =
    { ctx : Context.t;
      reducer : R.t;
      (* The instructions moved by [Move_to], per target block, most recently
         visited first. *)
      moved_instructions : finished Instruction.t list Block.Tbl.t
    }

  (* Create an output block for each input block. The entry's params come from
     the function ABI and are kept verbatim; other blocks drop the params [Ssa]
     scheduled for removal (unused, and droppable given their predecessors). *)
  let create_output_blocks (ctx : Context.t) =
    List.iter
      (fun (block : finished Block.t) ->
        let in_params = Block.params block in
        let params =
          in_params |> Array.to_list
          |> List.filter_map (fun param ->
              if Value.scheduled_for_removal param
              then None
              else Some (Value.typ param, Value.name param))
          |> Array.of_list
        in
        let out_block =
          if Block.equal block (Ssa.entry ctx.in_graph)
          then Ssa.entry ctx.out_graph
          else
            Block.create_with_names ctx.out_graph ~params
              ~cold:(Block.cold block) ~handler_dbg:(Block.handler_dbg block)
              ~entry_dbg:(Block.entry_dbg block)
        in
        Block.Tbl.replace ctx.block_map block out_block;
        (* Index the output values by the original param index, with
           [Omitted_since_unused] in the dropped slots; the kept output params
           line up with the kept input params in order. *)
        let out_params = Block.params out_block in
        let next = ref 0 in
        let param_values =
          Array.map
            (fun param ->
              if Value.scheduled_for_removal param
              then Terminator.Omitted_since_unused
              else
                let v = out_params.(!next) in
                incr next;
                Terminator.Arg v)
            in_params
        in
        Block.Tbl.replace ctx.block_param_values block param_values)
      (Ssa.blocks ctx.in_graph)

  (* The op-emission step: the reducer's [emit_op] hook, and when it defers, the
     default emission into the output graph. Framework calls use this helper
     directly so it can be inlined. [Context.t] stores a callback so the
     reducer's own [Cursor.emit_op] calls route back through it (see
     [Context.Cursor.emit_op]). *)
  let emit_op out_graph reducer c ~op ~dbg ~typ ~args =
    match R.emit_op reducer ~op ~dbg ~typ ~args with
    | Unchanged -> Ssa.Cursor.emit_op out_graph c op dbg typ args
    | Reduce f -> f c
    | Move_to _ -> Misc.fatal_error "Ssa_reducer: emit_op returned Move_to"

  let create (in_graph : finished Ssa.graph) ~keep_unused_ops =
    let out_graph =
      Ssa.create_graph (Ssa.function_info in_graph) ~keep_unused_ops
    in
    let in_graph_size = Ssa.blocks in_graph |> List.length in
    (* Map each input block to its output counterpart. *)
    let block_map = Block.Tbl.create (2 * in_graph_size) in
    let op_map = Instruction.Id.Tbl.create (20 * in_graph_size) in
    let block_param_values = Block.Tbl.create (2 * in_graph_size) in
    (* [ctx] and [reducer] are mutually recursive: the reducer is built from
       [ctx], but [ctx]'s stored hook calls into the reducer, so we tie the knot
       with a [lazy] reducer. Initialize the block maps before forcing it. *)
    let rec ctx : Context.t =
      { in_graph;
        out_graph;
        block_map;
        op_map;
        block_param_values;
        emit_op =
          (fun c ~op ~dbg ~typ ~args ->
            emit_op out_graph (Lazy.force reducer) c ~op ~dbg ~typ ~args)
      }
    and reducer : R.t Lazy.t = lazy (R.create ctx) in
    create_output_blocks ctx;
    let reducer = Lazy.force reducer in
    { ctx; reducer; moved_instructions = Block.Tbl.create 16 }

  (* Finish a block: run its terminator through the reducer's [finish_block]
     hook, and when the reducer returns a replacement, re-reduce that (it must
     shrink each round to terminate) before finishing. Unlike [emit_op] this is
     a pure framework step — the reducer never finishes a block itself — so it
     is not reachable through [Context.t]. *)
  let rec finish_block t c term ~dbg =
    match R.finish_block t.reducer ~dbg term with
    | Unchanged -> Ssa.Cursor.finish_block t.ctx.out_graph c ~dbg term
    | Reduce f ->
      let dbg, term = f c in
      finish_block t c term ~dbg
    | Move_to _ -> Misc.fatal_error "Ssa_reducer: finish_block returned Move_to"

  (* Default translation of one body instruction, returning the value(s) its
     results map to ([||] for a trap instruction). *)
  let default_translate_instruction t (instr : finished Instruction.t)
      (c : Cursor.t) : under_construction Value.t array =
    match instr with
    | Op { op; typ; args; dbg; name; _ } ->
      let vs =
        emit_op t.ctx.out_graph t.reducer c ~op ~dbg ~typ
          ~args:(Context.map_values t.ctx args)
      in
      (match name with
      | Some name when Array.length vs > 0 -> Value.set_name vs.(0) name
      | Some _ | None -> ());
      vs
    | Push_trap { handler } ->
      Cursor.emit_push_trap c ~handler:(Context.map_block t.ctx handler);
      [||]
    | Pop_trap { handler } ->
      Cursor.emit_pop_trap c ~handler:(Context.map_block t.ctx handler);
      [||]

  (* Record the value(s) an input instruction's results map to. *)
  let record_results t (instr : finished Instruction.t) vs =
    if Instruction.result_arity instr <> Array.length vs
    then
      Misc.fatal_errorf
        "Ssa_reducer: replacement arity %d does not match input arity %d.@ \
         Input: %a"
        (Array.length vs)
        (Instruction.result_arity instr)
        Instruction.print instr;
    match instr with
    | Op { id; _ } -> Instruction.Id.Tbl.replace t.ctx.op_map id vs
    | Push_trap _ | Pop_trap _ -> ()

  let move_instruction t (block : finished Block.t)
      (instr : finished Instruction.t) ~(target : finished Block.t) =
    (match instr with
    | Op _ -> ()
    | Push_trap _ | Pop_trap _ ->
      Misc.fatal_errorf "Ssa_reducer: cannot move trap instruction %a"
        Instruction.print instr);
    if Block.equal block target || not (Block.dominates block target)
    then
      Misc.fatal_errorf
        "Ssa_reducer: cannot move %a from block %a to block %a, which the \
         former does not strictly dominate"
        Instruction.print instr Block.print_id block Block.print_id target;
    let moved =
      Option.value (Block.Tbl.find_opt t.moved_instructions target) ~default:[]
    in
    Block.Tbl.replace t.moved_instructions target (instr :: moved)

  let emit_moved_instructions t (block : finished Block.t) c =
    match Block.Tbl.find_opt t.moved_instructions block with
    | None -> ()
    | Some moved ->
      Block.Tbl.remove t.moved_instructions block;
      List.iter
        (fun instr ->
          record_results t instr (default_translate_instruction t instr c))
        (List.rev moved)

  let check_no_pending_moves t =
    if Block.Tbl.length t.moved_instructions > 0
    then
      Misc.fatal_error
        "Ssa_reducer: instructions were moved to a block outside the graph"

  let visit_instruction t (block : finished Block.t) c ~instr_index =
    let instr = Array.get (Block.body block) instr_index in
    match R.visit_instruction t.reducer block ~instr_index with
    | Reduce f -> record_results t instr (f c)
    | Unchanged ->
      record_results t instr (default_translate_instruction t instr c)
    | Move_to target -> move_instruction t block instr ~target

  let visit_terminator t (block : finished Block.t) c =
    let dbg, terminator =
      match R.visit_terminator t.reducer block with
      | Reduce f -> f c
      | Unchanged ->
        ( Block.terminator_dbg block,
          Context.map_terminator t.ctx (Block.terminator block) )
      | Move_to _ ->
        Misc.fatal_error "Ssa_reducer: visit_terminator returned Move_to"
    in
    finish_block t c terminator ~dbg

  let visit_block t (block : finished Block.t) ~ppf_dump =
    let out_block = Context.map_block t.ctx block in
    let c = Cursor.start out_block in
    try
      emit_moved_instructions t block c;
      Array.iteri
        (fun instr_index _ -> visit_instruction t block c ~instr_index)
        (Block.body block);
      visit_terminator t block c
    with exn ->
      let bt = Printexc.get_raw_backtrace () in
      Format.fprintf ppf_dump
        "*** Ssa_reducer.run error for %s while processing block %a: %s@.*** \
         Input SSA:@.%a@."
        (Ssa.function_info t.ctx.in_graph).sym_name Block.print_id block
        (Printexc.to_string exn) Ssa_print.print t.ctx.in_graph;
      Printexc.raise_with_backtrace exn bt

  let run ~ppf_dump ?(keep_unused_ops = false) (in_graph : finished Ssa.graph) :
      finished Ssa.graph =
    let t = create in_graph ~keep_unused_ops in
    (* Walk the input graph in [blocks] order, which already guarantees each
       block's dominators come before it. *)
    List.iter (visit_block t ~ppf_dump) (Ssa.blocks in_graph);
    check_no_pending_moves t;
    Ssa.finish_graph t.ctx.out_graph
end

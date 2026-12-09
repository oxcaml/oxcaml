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

(** The parts of the {!Ssa} interface that do not depend on the operations of
    the graph, and the signature of an SSA graph over a given type of
    operations. See {!Ssa} for an overview. *)

(** The callee of a [Call] terminator. [Direct] / [Indirect] are calls to OCaml
    functions; [External] / [Probe] are primitive calls, which cannot be tail
    called. *)
type call_op =
  | Direct of Cmm.symbol
  | Indirect of Cmm.symbol list option
  | External of Cfg_intf.S.external_call_operation
  | Probe of
      { name : string;
        handler_code_sym : string;
        enabled_at_init : bool
      }

module Function_info = struct
  type t =
    { sym_name : string;
      parameters : (Backend_var.With_provenance.t * Cmm.machtype) list;
      codegen_options : Cmm.codegen_option list;
      dbg : Debuginfo.t;
      poll : Lambda.poll_attribute;
      ret_type : Cmm.machtype
    }

  let flattened_parameters function_info =
    List.map snd function_info.parameters |> Array.concat
end

(** The operations of the [Op] instructions of a graph. *)
module type Op = sig
  type t

  (** Print an operation applied to [num_args] arguments, the [i]-th of which
      [print_arg] prints. *)
  val print :
    print_arg:(Format.formatter -> int -> unit) ->
    num_args:int ->
    Format.formatter ->
    t ->
    unit

  (** See [Instruction.is_removable_when_unused]. *)
  val is_removable_when_unused : t -> bool

  (** See [Instruction.has_side_effect]. *)
  val has_side_effect : t -> bool
end

module type S = sig
  (** The operation of an [Op] instruction. *)
  type op

  type nonrec call_op = call_op

  module Function_info = Function_info

  (** Phantom tags for a graph's construction state. They are abstract, so a
      [finished] graph and an [under_construction] one are distinct types to
      every caller — but inside [Ssa] itself they are defined as the same type,
      which is what lets [finish_graph] re-tag a graph in place without copying
      or casting. *)
  type under_construction

  type finished

  (** An SSA graph. ['g] is [under_construction] or [finished]; see {!Ssa}. *)
  type 'g graph

  (** [usage_count] is [int], but kept abstract to prevent access during
      construction. *)
  type usage_count

  type 'g block

  module Instruction : sig
    (** IDs of [Op] instructions, usable as table indices. The ['g] phantom is
        the construction state of the owning graph, like everywhere else, so an
        ID-keyed container cannot mix instructions of differently-staged graphs.
        IDs are only unique within one graph, so containers must still not mix
        instructions of two graphs in the same state. *)
    module Id : sig
      type 'g t

      val equal : 'g t -> 'g t -> bool

      (** An instruction keeps its ID when its graph is finished. *)
      val finished : under_construction t -> finished t

      module Tbl : sig
        type 'g key = 'g t

        type ('g, 'a) t

        val create : int -> ('g, 'a) t

        val find : ('g, 'a) t -> 'g key -> 'a

        val find_opt : ('g, 'a) t -> 'g key -> 'a option

        val replace : ('g, 'a) t -> 'g key -> 'a -> unit
      end
    end

    type 'g op_data = private
      { id : 'g Id.t;
        op : op;
        typ : Cmm.machtype;
        args : 'g value array;
        dbg : Debuginfo.t;
        mutable usage_count : usage_count;
        mutable name : Backend_var.t option
            (** Optional name, irrelevant for the semantics. *)
      }

    and 'g t = private
      | Op of 'g op_data
      | Push_trap of { handler : 'g block }
      | Pop_trap of { handler : 'g block }

    and 'g value = private
      | Res of 'g op_data * int
          (** A result of an SSA instruction, the [int] is the index of the
              output, for example [0] for single-output instructions. *)
      | Block_param of 'g block * int
          (** A block parameter, the [int] is the index of the block parameter
              starting from [0]. *)

    (** The number of results produced by an instruction. *)
    val result_arity : 'g t -> int

    (** Whether the instruction can be deleted when none of its results are
        used. Implies [not (has_side_effect t)]; additionally [false] for
        instructions that are kept for non-semantic reasons (debug info,
        emit-time constraints). *)
    val is_removable_when_unused : 'g t -> bool

    (** Whether the instruction has an effect that is observable without using
        its results (e.g. writing to memory). Unlike [is_removable_when_unused],
        this is [false] for debug-info markers. *)
    val has_side_effect : 'g t -> bool

    (** Number of uses of the instruction's results. A finished op that survives
        pruning but has no result uses (e.g. one kept for its side effects)
        reports [0]. *)
    val usage_count : finished op_data -> int

    val print : Format.formatter -> 'g t -> unit
  end

  module Value : sig
    type 'g t = 'g Instruction.value

    val equal : 'g t -> 'g t -> bool

    val typ : 'g t -> Cmm.machtype_component

    (** Set the [name] hint on the value's defining [Op] (for a [Res]) or block
        parameter (for a [Block_param]); a no-op for values that already have a
        name (the first name wins). Construction only. *)
    val set_name : under_construction t -> Backend_var.t -> unit

    val name : 'g t -> Backend_var.t option

    (** Usage count of the underlying block parameter or operation, [0] if it
        has no uses (or is scheduled for removal; see {!scheduled_for_removal}).
        Does not distinguish the different results of an operation, adding them
        all together into a single count. *)
    val usage_count : finished t -> int

    (** Whether the metadata pass scheduled this value for removal, so its
        incoming args were not counted. For a block param this means it has no
        uses AND every predecessor feeds it through a positional
        [Continue (Goto _)] arg (so that arg can be dropped too) — a param
        reached at a runtime-fixed position (a call/invalid result or an
        exception bucket) is kept even when unused. For an [Op] result it never
        holds in a finished graph (such ops are pruned). {!Ssa_reducer} uses it
        to decide which block params to drop. *)
    val scheduled_for_removal : finished t -> bool

    val print : Format.formatter -> 'g t -> unit
  end

  (** Where control transfers after a terminator. *)
  type 'g continuation =
    | Goto of 'g block  (** jump to this block, passing the args *)
    | Return  (** return the args from the function *)
    | Raise of Lambda.raise_kind
        (** raise the args to the topmost handler in the enclosing block's
            [block_end_trap_stack]; if that stack is empty, the exception
            escapes the function *)
    | Unreachable
        (** control never returns. Only allowed on a [Call] to a function that
            does not return ([Cursor.finish_block] checks this); it can still
            raise (via [may_raise]). *)

  module Terminator : sig
    type 'g arg =
      | Arg of 'g Value.t
      | Omitted_since_unused

    type 'g t =
      | Continue of
          { continuation : 'g continuation;
            args : 'g arg array
                (** For [Goto b], positional args for [b]'s params (a dead
                    param's arg can be [Omitted_since_unused]); for [Return] /
                    [Raise] the returned / raised values. *)
          }
      | Switch of
          { index : 'g Value.t;
            targets : 'g block array
                (** Control goes to [targets.(index)]. [index] being out of
                    range is undefined behavior. A two-target switch is the
                    boolean branch: [targets.(0)] is the false edge,
                    [targets.(1)] the true edge. *)
          }
      | Call of
          { op : call_op;
            args : 'g Value.t array;
            continuation : 'g continuation;
                (** [Goto b]: a normal call returning its results as [b]'s block
                    params. [Return]: a tail call. [Unreachable]: a call that
                    does not return. [Raise] is not allowed
                    ([Cursor.finish_block] checks this). *)
            may_raise : bool;
            nontail : bool
                (** If [true], this call must not be tail-call optimized.
                    Incompatible with a [Return] continuation ([finish_block]
                    checks this). *)
          }
      | Invalid of
          { message : string;
            args : 'g Value.t array;
            continuation : 'g block option
          }

    val print : Format.formatter -> 'g t -> unit
  end

  module Block : sig
    (** A block. ['g] is the construction state of the owning graph: it keeps
        finished and under_construction blocks apart, but blocks of two graphs
        in the same state (unfortunately) share a type. *)
    type 'g t = 'g block

    (** Create a new block with parameters of the given types. [handler_dbg] is
        the [Cmm.Ccatch] handler's [dbg] for blocks that are handlers, and
        [Debuginfo.none] otherwise (see [handler_dbg]). [entry_dbg] is the
        debuginfo of the arm of a [Cmm.Cifthenelse] or [Cmm.Cswitch] for blocks
        that start such an arm, and [Debuginfo.none] otherwise (see
        [entry_dbg]). *)
    val create :
      under_construction graph ->
      params:Cmm.machtype ->
      cold:bool ->
      handler_dbg:Debuginfo.t ->
      entry_dbg:Debuginfo.t ->
      under_construction t

    val create_with_names :
      under_construction graph ->
      params:(Cmm.machtype_component * Backend_var.t option) array ->
      cold:bool ->
      handler_dbg:Debuginfo.t ->
      entry_dbg:Debuginfo.t ->
      under_construction t

    val equal : 'g t -> 'g t -> bool

    val compare : 'g t -> 'g t -> int

    val hash : 'g t -> int

    (** Block-keyed containers. Keys are compared by ID, so a container must
        only hold blocks of a single graph. *)
    module Map : Map.S with type key = finished t

    module Set : Set.S with type elt = finished t

    module Tbl : Hashtbl.S with type key = finished t

    val print_id : Format.formatter -> 'g t -> unit

    (** An array of [Block_param] values for this block's parameters. *)
    val params : 'g t -> 'g Value.t array

    (** The [Block_param] value for the block's [index]-th parameter. *)
    val param : 'g t -> int -> 'g Value.t

    (** The machine types of the block parameters. *)
    val params_machtype : 'g t -> Cmm.machtype

    (** Whether the block was created cold (see [create]). *)
    val cold : 'g t -> bool

    (* The following queries are only meaningful once [finish_graph] has
       populated the graph metadata. *)

    val predecessors : finished t -> finished t list

    val may_raise : finished t -> bool

    (** Structural successors of a terminator, not including the implicit
        exception successor derived from [block_end_trap_stack]. *)
    val non_exn_successors : finished t -> finished t list

    (** All successors of a block, including [exn_successor]. *)
    val all_successors : finished t -> finished t list

    (** The implicit exception successor of the block: the topmost handler in
        [block_end_trap_stack], if the terminator can raise. *)
    val exn_successor : finished t -> finished t option

    (** Trap stack at the end of the block, innermost handler first. *)
    val block_end_trap_stack : finished t -> finished t list

    val dominates : finished t -> finished t -> bool

    val common_dominator : finished t -> finished t -> finished t

    (** The immediate dominator of a block (the entry dominates itself). *)
    val immediate_dominator : finished t -> finished t

    (** The depth of a block in the dominator tree (the entry has depth 0). *)
    val dominator_depth : finished t -> int

    (** A finished block's body, in program order. *)
    val body : finished t -> finished Instruction.t array

    val terminator : finished t -> finished Terminator.t

    val terminator_dbg : finished t -> Debuginfo.t

    (** The [Cmm.Ccatch] handler's [dbg], for blocks that are handlers (passed
        at block creation). [Cfg_of_ssa] attaches it to the exception-bucket
        move at the entry of a trap handler, matching
        [Cfg_selectgen.setup_catch_handler]. *)
    val handler_dbg : finished t -> Debuginfo.t

    (** The debuginfo of the arm of a [Cmm.Cifthenelse] or [Cmm.Cswitch] that
        starts at this block (passed at block creation). [Cfg_of_ssa] gives it
        to the instructions at the start of the block that have no debuginfo of
        their own, matching [Cfg_selectgen]. *)
    val entry_dbg : finished t -> Debuginfo.t
  end

  module Cursor : sig
    type t

    (** A new cursor pointing to the given block. *)
    val start : under_construction Block.t -> t

    (** Move the given cursor to the given block. Asserts that the cursor used
        to point to a finished block. *)
    val move : t -> new_pos:under_construction Block.t -> unit

    (** [true] if the cursor's current block has had its terminator sealed by
        [finish_block]. *)
    val is_finished : t -> bool

    (** Emit an [Op] into the cursor's block, allocating a fresh
        [Instruction.Id.t]. Returns one [Res] value per result in the
        [Cmm.machtype]. This is the only way to produce [Res] values, which
        guarantees they always refer to an emitted instruction with an in-range
        output index. *)
    val emit_op :
      under_construction graph ->
      t ->
      op ->
      Debuginfo.t ->
      Cmm.machtype ->
      under_construction Value.t array ->
      under_construction Value.t array

    (** Emit a [Push_trap] / [Pop_trap] into the cursor's block. *)
    val emit_push_trap : t -> handler:under_construction Block.t -> unit

    val emit_pop_trap : t -> handler:under_construction Block.t -> unit

    (** Seal the cursor's block with the given terminator. *)
    val finish_block :
      under_construction graph ->
      t ->
      dbg:Debuginfo.t ->
      under_construction Terminator.t ->
      unit
  end

  (** Create a fresh graph in the under_construction state, with its [entry]
      block already created from [function_info.parameters]. *)
  val create_graph :
    Function_info.t -> keep_unused_ops:bool -> under_construction graph

  val function_info : 'g graph -> Function_info.t

  (** The function-start block, created at [Ssa.create_graph] time using
      [function_info.parameters] as its parameters. *)
  val entry : 'g graph -> 'g Block.t

  (** Populate metadata (predecessors, trap stacks, dominators, use counts),
      prune unreachable blocks and instructions, and transition the graph to
      finished. A graph must be finished exactly once. *)
  val finish_graph : under_construction graph -> finished graph

  (** The graph's blocks in an order based on the order of calling
      [Cursor.finish_block], but where every block's dominators precede it. *)
  val blocks : finished graph -> finished Block.t list
end

(** An instance of {!S}, with an [Export] module meant to be opened, for the
    names that are used everywhere. [Export] is not part of {!S} because module
    aliases cannot refer to functor parameters. *)
module type S_with_export = sig
  include S

  module Export : sig
    module Instruction = Instruction
    module Value = Value
    module Terminator = Terminator
    module Block = Block
    module Cursor = Cursor

    type nonrec finished = finished

    type nonrec under_construction = under_construction
  end
end

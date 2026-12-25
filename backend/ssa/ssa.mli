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

(** SSA graph interface.

    An SSA graph is a control flow graph where def-use edges are expressed as
    direct inputs of instructions. Instead of phi functions, we use continuation
    passing style block parameters. Instructions, instruction inputs (values)
    and blocks are mutually recursive and refer to each other directly.

    There are two instances of the graph, which differ in the operations of
    their [Op] instructions: {!Unselected} graphs, built by {!Ssa_of_cmm}, hold
    [Cmm] operations ({!Cmm_op}), which {!Ssa_selection} lowers to the
    [Operation.t]s of {!Selected} graphs. All later passes and {!Cfg_of_ssa}
    work on {!Selected} graphs. Both instances share the signature
    {!Ssa_intf.S}, but none of their types, so a graph cannot be passed to a
    pass of the wrong stage.

    An SSA graph is a value of type ['g graph]. The phantom parameter ['g]
    records the graph's construction state and is one of:

    - under_construction: the graph is being built. Blocks are created with
      [Block.create] and filled in through the imperative [Cursor] interface
      ([Cursor.emit_op] / [Cursor.finish_block]); the predecessor / dominator /
      use-count metadata is not yet populated.

    - finished: [finish_graph] has run. The metadata is populated and the
      graph-level queries ([blocks], the dominator/predecessor queries on
      [Block], [body] / [terminator]) become available.

    The phantom flows through every SSA type: ['g Block.t], ['g instruction],
    ['g terminator] all carry it, so a finished block/instruction and an
    under_construction one are distinct types. The type checker therefore
    refuses to mix references between the read-only finished input of a
    transformation and the under_construction output it is producing in
    {!Ssa_reducer}.

    The phantom only distinguishes construction states, not graphs: two graphs
    in the same state share all types, and block/instruction IDs restart at zero
    for each graph, so they are only unique within their graph. Code that keys
    containers by ID (e.g. [Block.Tbl]) must not mix blocks or instructions of
    different graphs.

    Compared to CFG, control flow has been unified. Where control goes next is
    factored into a shared [continuation] ([Goto] a block, [Return] from the
    function, or [Raise] to the enclosing handler), so that [Continue] is the
    single unconditional transfer (an ordinary jump, a return, or a raise), and
    [Call] is the single call form — a [Call] whose [continuation] is [Return]
    is a tail call. [Switch] is the only conditional; a two-target [Switch] is
    the boolean branch, with [targets.(0)] the false edge and [targets.(1)] the
    true edge. A self-recursive tail call is just a [Continue (Goto entry)]
    back-edge. *)

(** A [Cmm] constant, kept in its [Cmm] form until instruction selection. *)
module Cmm_constant : sig
  type t =
    | Int of int
    | Natint of nativeint
    | Float32 of int32
    | Float of float
    | Vec128 of Cmm.vec128_bits
    | Vec256 of Cmm.vec256_bits
    | Vec512 of Cmm.vec512_bits
    | Mask of int64
    | Symbol of Cmm.symbol

  val machtype : t -> Cmm.machtype

  val to_expression : t -> Debuginfo.t -> Cmm.expression
end

(** The operations of {!Unselected} graphs. An [Operation] is never one that
    [Ssa] represents differently: calls, probes and raises are terminators, and
    [Ctuple_field] is a projection of the results of another instruction. *)
module Cmm_op : sig
  (** The conditions of two-target [Switch]es, as chosen by
      [Cfg_selectgen.select_condition]. They are applied to the already
      evaluated arguments of the condition. *)
  type condition =
    | Int_comparison of Cmm.integer_comparison
    | Int_comparison_imm of Cmm.integer_comparison * int
        (** The comparison of the argument with the constant. *)
    | Float_comparison of Cmm.float_width * Cmm.float_comparison
    | Is_odd

  type t =
    | Operation of Cmm.operation
    | Constant of Cmm_constant.t
    | Condition of condition  (** The 0/1 result of a branch condition. *)
    | Name_for_debugger of
        { ident : Backend_var.t;
          which_parameter : int option;
          provenance : Backend_var.Provenance.t option
        }  (** Names the values of its arguments for the debugger. *)
end

module Unselected : Ssa_intf.S_with_export with type op = Cmm_op.t

module Selected : Ssa_intf.S_with_export with type op = Operation.t

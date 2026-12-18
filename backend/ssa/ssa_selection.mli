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

(** Instruction selection: lowers an {!Ssa.Unselected} graph to an
    {!Ssa.Selected} graph, like {!Cfg_selectgen} does for the same [Cmm] code.
*)

(** The let-bindings of the [Cmm] code a graph was built from, which
    [Cfg_selectgen] sees as part of the expressions they occur in: for an
    expression [Clet (v1, e1, ... Clet (vn, en, e) ...)] where [e] is computed
    by an instruction, that instruction is mapped to the instructions computing
    [e1], ..., [en], or to [None] if some [ei] is not computed by a single
    instruction. Bindings of variables to variables are omitted. *)
type cmm_lets =
  ( Ssa.Unselected.finished,
    Ssa.Unselected.finished Ssa.Unselected.Instruction.Id.t list option )
  Ssa.Unselected.Instruction.Id.Tbl.t

val run :
  ppf_dump:Format.formatter ->
  keep_unused_ops:bool ->
  cmm_lets:cmm_lets ->
  Ssa.Unselected.finished Ssa.Unselected.graph ->
  Ssa.Selected.finished Ssa.Selected.graph

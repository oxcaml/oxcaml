(******************************************************************************
 *                                  OxCaml                                    *
 *                               Jane Street                                  *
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

(** The call graph profile handed to the linker for function reordering: the
    SHT_LLVM_CALL_GRAPH_PROFILE section (".llvm.call_graph_profile"), by which
    lld sorts the functions of the executable without needing any flag (the
    algorithm is chosen by --call-graph-profile-sort, cdsort by default). Its
    entries are (caller, callee, weight), with the caller and callee named by
    relocations against symbols, so that the linker skips unknown symbols and
    the section never reaches the output.

    The edges come from the build that uses the profile ([Cfg_fdo_call_graph]).
    Callees that the profile names by entry position are referenced by an alias
    symbol ([alias_symbol]), which the callee's compilation unit defines at its
    entry when the profile knows the function. *)

module Callee : sig
  type t =
    | Symbol of string  (** A function by symbol name. *)
    | Entry of Fdo_counter.Position_hash.t
        (** A function by the hash of its entry position. *)

  (** The function's symbol, or its alias ([alias_symbol]). *)
  val symbol : t -> Asm_targets.Asm_symbol.t
end

(** The alias symbol naming a function by the hash of its entry position. *)
val alias_symbol : Fdo_counter.Position_hash.t -> Asm_targets.Asm_symbol.t

(** Records an edge of the current compilation unit. The weights of edges with
    the same endpoints are summed. *)
val add_edge : from:string -> callee:Callee.t -> weight:int64 -> unit

val reset : unit -> unit

(** Emits the section for the current compilation unit, unless it has no edge,
    and resets the edges. *)
val emit_section : unit -> unit

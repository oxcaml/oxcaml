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

(** Call graph profile for linker-driven function reordering. Collects weighted
    call edges for the current compilation unit and emits them into the
    [".llvm.call_graph_profile"] section for lld.

    Callees identified by entry position are referenced via {!alias_symbol},
    which the callee's unit defines when the function's entry ran in the
    profile. *)

module Callee : sig
  type t =
    | Symbol of string  (** A function by symbol name. *)
    | Entry of Fdo_counter.Position_hash.t
        (** A function by the hash of its entry position. *)

  (** Returns the symbol for a [Symbol], or [alias_symbol] for an [Entry]. *)
  val symbol : t -> Asm_targets.Asm_symbol.t
end

(** Returns the alias symbol for a function's entry position hash. *)
val alias_symbol : Fdo_counter.Position_hash.t -> Asm_targets.Asm_symbol.t

(** Records an edge of the current compilation unit. The weights of edges with
    the same endpoints are summed. *)
val add_edge : from:string -> callee:Callee.t -> weight:int64 -> unit

val reset : unit -> unit

(** Emits the section of the current compilation unit if it has edges. *)
val emit_section : unit -> unit

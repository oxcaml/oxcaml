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

@@ portable

(** Lean values that several domains may use: before a value is made reachable
    from another domain, every mutable object of the runtime reachable from it
    is marked as shared, and protects itself from then on. *)

(** A value that has been shared, or that only the calling domain can reach. *)
type t : value mod portable contended

(** The value. *)
val get : t -> Obj.t

(** Marks every mutable object of the runtime reachable from the value, which
    the calling domain must be entitled to use, as shared. *)
val share : Obj.t -> t

(** As [share], for what stores the value itself. *)
val share_value : Obj.t -> unit

(** The value seen as shared, without visiting it: for a value held by an
    object that is not itself marked as shared, which only the calling domain
    can reach. Nothing checks this. Only for [Lean_task] and [Lean_io]. *)
val local : Obj.t -> t

(** Shares a value that every domain can reach from then on, such as a constant
    of a module. To be called before the value is published: before any other
    domain can reach it. *)
val persist : 'a -> 'a

(** How blocks are laid out, for [Lean_copy] and [Lean_share_common]. *)

(** The length of the scanned prefix of a constructor block: all its fields,
    unless it is mixed. Not for a closure, whose first fields hold code (see
    [start_of_environment]). *)
val scannable_fields : Obj.t -> int

(** The first field of the environment of a closure. *)
val start_of_environment : Obj.t -> int

(** The closure that a pointer into the middle of a set of closures is part
    of. *)
val enclosing_closure : Obj.t -> Obj.t

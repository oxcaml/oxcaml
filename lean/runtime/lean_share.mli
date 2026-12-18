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

(** Lean values that are passed from one domain to another. Any Lean value may
    be used by several domains at once, because every mutable object of the
    runtime synchronises its own accesses (see [lean_share.ml]). Nothing is done
    to a value before another domain can reach it. *)

(** A Lean value that may be passed to another domain. *)
type t : value mod portable contended

(** The value. *)
val get : t -> Obj.t

(** The value, as one that may be passed to another domain. *)
val share : Obj.t -> t

(** Does nothing. Lean's runtime marks the objects reachable from a value
    ([lean_mark_mt]) at the points where this function is called. *)
val share_value : Obj.t -> unit

(** As [share]. *)
val local : Obj.t -> t

(** Returns the value unchanged: [lean_mark_persistent]. Lean's runtime marks
    the objects reachable from a value that every thread will be able to reach,
    such as a constant of a module. *)
val persist : 'a -> 'a

(** The layout of blocks, for use by [Lean_copy] and [Lean_share_common]. *)

(** The length of the scannable prefix of a constructor block. This is the
    number of fields, unless the block is a mixed block. Not for closures, whose
    first fields contain code pointers (see [start_of_environment]). *)
val scannable_fields : Obj.t -> int

(** The index of the first field of the environment of a closure. *)
val start_of_environment : Obj.t -> int

(** The closure block that contains a pointer into the middle of a set of
    closures. *)
val enclosing_closure : Obj.t -> Obj.t

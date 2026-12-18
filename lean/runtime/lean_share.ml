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

(** Lean values that are passed from one domain to another.

    Lean code is not checked by OxCaml's type checker, so there is no static
    record of which values are safe to pass to another domain. A value can
    become reachable from another domain through the closure of a task, as the
    result of a task, as the value of a promise, or by being written to a
    reference or computed by a thunk that another domain can reach.

    Lean's runtime first visits everything reachable from such a value, and
    marks each object in its header ([lean_mark_mt]). The mark has two uses
    there. The reference count of a marked object is updated atomically, and a
    marked reference is read and written atomically.

    Neither use requires a mark here, so a value is not visited, and passing it
    to another domain costs nothing. There are no reference counts. The values
    that Lean code builds are immutable, including arrays (see
    [lean_vector.ml]). The objects of the runtime that can change are
    references, thunks and tasks, which always read and write their state
    atomically (see [Lean_ref], [Lean_thunk] and [Lean_task]), and handles and
    child processes, which have locks (see [Lean_io]). Any Lean value may
    therefore be used by several domains at once.

    A visit would also be expensive here. Only the runtime's own objects have a
    field for a mark, so a visit could not stop at a constructor that an earlier
    visit had already reached. *)

type t : value mod portable contended = { value : Obj.t }
[@@unboxed] [@@unsafe_allow_any_mode_crossing]
(* The mode crossing relies on the fact that any Lean value may be used by
   several domains at once, for the reasons given above. *)

let[@inline] get t = t.value

let[@inline] share value = { value }

let[@inline] share_value (_ : Obj.t) = ()

let local = share

(** Called where Lean's runtime calls [lean_mark_persistent]: on the constants
    of a module, on the result of an [initialize] declaration
    ([Lean_io.oxcaml_mark_persistent]), and on the values passed to
    [Runtime.markPersistent] and [Runtime.markMultiThreaded]. *)
let[@inline] persist (value : 'a) : 'a = value

(** The index of the first field of the environment of a closure. The fields
    before it contain code pointers and unboxed values, and must not be
    visited. *)
let start_of_environment closure =
  let info = Obj.raw_field closure 1 in
  Nativeint.to_int
    (Nativeint.shift_right_logical (Nativeint.shift_left info 9) 10)

(** The closure block that contains [infix], a pointer into the middle of a set
    of closures. *)
let enclosing_closure infix =
  Obj.add_offset infix (Int32.of_int (-(Obj.size infix * (Sys.word_size / 8))))

(** The length of the scannable prefix of [block], a constructor block. *)
let scannable_fields block =
  match Obj.Uniform_or_mixed.(repr (of_block block)) with
  | Uniform -> Obj.size block
  | Mixed { scannable_prefix_len } -> scannable_prefix_len

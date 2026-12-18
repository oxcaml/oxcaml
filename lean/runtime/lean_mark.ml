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

(** Marks for the runtime's mutable objects and for arrays.

    Lean marks an object as shared between threads in its header. There is no
    such header here. Instead, every mutable object of the runtime (a reference,
    a thunk or a task) has a mark as its first field, which records the kind of
    the object and whether it may be reached from several domains. Arrays also
    carry a mark, for the sake of their elements, although no other part of an
    array is ever written. [Lean_share] distinguishes these objects from all the
    other values built by Lean code by comparing the first field of a block with
    the marks. No other value contains a mark. *)

type kind =
  | Array
  | Byte_array
  | Float_array
  | Ref
  | Thunk
  | Task
  | Nothing

type t =
  { kind : kind;
    shared : bool
  }

let array_local = { kind = Array; shared = false }

let array_shared = { kind = Array; shared = true }

let byte_array_local = { kind = Byte_array; shared = false }

let byte_array_shared = { kind = Byte_array; shared = true }

let float_array_local = { kind = Float_array; shared = false }

let float_array_shared = { kind = Float_array; shared = true }

let ref_local = { kind = Ref; shared = false }

let ref_shared = { kind = Ref; shared = true }

let thunk_local = { kind = Thunk; shared = false }

let thunk_shared = { kind = Thunk; shared = true }

let task_local = { kind = Task; shared = false }

let task_shared = { kind = Task; shared = true }

let[@inline] kind t = t.kind

let[@inline] is_shared t = t.shared

(** The result of [find] for anything that is not a mark. *)
let nothing = { kind = Nothing; shared = false }

let marks =
  [ array_local;
    array_shared;
    byte_array_local;
    byte_array_shared;
    float_array_local;
    float_array_shared;
    ref_local;
    ref_shared;
    thunk_local;
    thunk_shared;
    task_local;
    task_shared ]

(** [x] itself if it is a mark, and [nothing] otherwise. *)
let find (x : Obj.t) =
  let rec go = function
    | [] -> nothing
    | mark :: marks -> if x == Obj.repr mark then mark else go marks
  in
  go marks

let shared t =
  match t.kind with
  | Array -> array_shared
  | Byte_array -> byte_array_shared
  | Float_array -> float_array_shared
  | Ref -> ref_shared
  | Thunk -> thunk_shared
  | Task -> task_shared
  | Nothing -> nothing

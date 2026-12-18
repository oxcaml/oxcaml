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

(** Marks of the runtime's mutable objects, and of arrays: each has one as its
    first field, which says what the object is and whether several domains may
    reach it. *)

(** What a marked object is: [Nothing] for anything that is not a mark. *)
type kind = private
  | Array
  | Byte_array
  | Float_array
  | Ref
  | Thunk
  | Task
  | Nothing

(** Marks are compared with [==]. *)
type t : immutable_data

(** What the object of a mark is. *)
val kind : t -> kind

(** Whether the object of a mark may be reached from several domains. *)
val is_shared : t -> bool

(** The mark of an array that only one domain can reach. *)
val array_local : t

(** The mark of an array that several domains may reach. *)
val array_shared : t

(** The mark of a [ByteArray] that only one domain can reach. *)
val byte_array_local : t

(** The mark of a [ByteArray] that several domains may reach. *)
val byte_array_shared : t

(** The mark of a [FloatArray] that only one domain can reach. *)
val float_array_local : t

(** The mark of a [FloatArray] that several domains may reach. *)
val float_array_shared : t

(** The mark of a reference that only one domain can reach. *)
val ref_local : t

(** The mark of a reference that several domains may reach. *)
val ref_shared : t

(** The mark of a thunk that only one domain can reach. *)
val thunk_local : t

(** The mark of a thunk that several domains may reach. *)
val thunk_shared : t

(** The mark of a task that only one domain can reach. *)
val task_local : t

(** The mark of a task that several domains may reach. *)
val task_shared : t

(** What [find] gives for anything that is not a mark. *)
val nothing : t

(** The mark that the value is, if it is one. *)
val find : Obj.t -> t

(** The mark of the same kind of object once it is shared. *)
val shared : t -> t

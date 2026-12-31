(******************************************************************************
 *                                   OxCaml                                   *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                             Apache License 2.0                             *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Parts of this file are derived from Lean 4, which is                       *
 * Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or    *
 * its affiliates, and other contributors, and is released under the Apache   *
 * License, Version 2.0. Those parts have been modified.                      *
 *                                                                            *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may    *
 * not use this file except in compliance with the License. You may obtain a  *
 * copy of the License in the file LICENSE in this directory, or at           *
 *                                                                            *
 *     http://www.apache.org/licenses/LICENSE-2.0                             *
 *                                                                            *
 * Unless required by applicable law or agreed to in writing, software        *
 * distributed under the License is distributed on an "AS IS" BASIS, WITHOUT  *
 * WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the   *
 * License for the specific language governing permissions and limitations    *
 * under the License.                                                         *
 ******************************************************************************)

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** The kinds and the layout of the blocks that a Lean value can reach, for the
    traversals of [Lean_copy] and [Lean_share_common]. *)

(** The kind of a block. An object of the runtime that has no mark and is not an
    external object, such as a child process, is a [Constructor]. *)
type kind =
  | Array  (** A Lean array (see [Lean_array]). *)
  | Byte_array  (** A [ByteArray]. *)
  | Float_array  (** A [FloatArray]. *)
  | Ref  (** A reference. *)
  | Thunk  (** A thunk. *)
  | Task  (** A task. *)
  | Promise
      (** A block with one field, which contains a task that has not finished. A
          promise that has not been resolved is such a block. A constructor with
          one field that contains an unfinished task cannot be distinguished
          from it. *)
  | Closure  (** A closure, or a set of closures. *)
  | Infix  (** A pointer into the middle of a set of closures. *)
  | Leaf
      (** A string, a boxed float, a flat array of floats or a boxed number
          ([int64], [nativeint], [int32] or [float32]). None of its fields is a
          value. *)
  | External
      (** A value that represents an external object, such as a handle or a
          lock. This is a custom block other than a boxed number, an abstract
          block, an OxCaml object (see [Lean_mark.external_object]), a lazy
          value or a continuation. *)
  | Constructor
      (** Any other block. Its first [scannable_fields] fields are values. *)

(** The kind of a block. Not for an immediate value. *)
val classify : Obj.t -> kind

(** The length of the scannable prefix of a [Constructor]. This is the number of
    fields, unless the block is a mixed block. Not for closures, whose first
    fields contain code pointers (see [start_of_environment]). *)
val scannable_fields : Obj.t -> int

(** The index of the first field of the environment of a [Closure]. The fields
    before it contain code pointers and unboxed values, and must not be visited.
*)
val start_of_environment : Obj.t -> int

(** The [Closure] that contains an [Infix] pointer. *)
val enclosing_closure : Obj.t -> Obj.t

(** The bits of a boxed number. Those of a 32-bit number are in the low half of
    the result, and the other half is zero. *)
val number_bits : Obj.t -> nativeint

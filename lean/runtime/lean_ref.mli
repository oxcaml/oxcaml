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

(** Lean's references ([ST.Ref], [IO.Ref]). Every reference is read and written
    atomically, so several domains may use it at once. *)

(** A Lean reference: an [ST.Ref], and so an [IO.Ref]. *)
type t

(** Creates a reference that contains the value: [ST.Prim.mkRef]. *)
val make : Lean_value.t -> t @@ portable

(** The value of the reference: [ST.Prim.Ref.get]. *)
val get : t -> Lean_value.t

(** Empties the reference until [put] fills it again. Until then, [get], [take]
    and [swap] wait. A task that calls one of them on a reference that it has
    itself emptied waits indefinitely, whereas Lean ends the program with the
    internal panic "null reference read" if no other thread can reach the
    reference. *)
val take : t -> Lean_value.t

(** Fills the reference without waiting. This is how a reference is given back
    after a [take]. *)
val put : t -> Lean_value.t -> unit @@ portable

(** Replaces the value of the reference and returns the old one:
    [ST.Prim.Ref.swap]. *)
val swap : t -> Lean_value.t -> Lean_value.t

(** Performed by a task of the pool ([Lean_task]) that is waiting for another
    task to finish an operation, and cannot be notified when it has. *)
type _ Effect.t += Yield : unit Effect.t

(** Waits briefly for another task, for longer the longer the caller has already
    waited. The argument is the number of previous waits. Where no task can
    yield, waits until [ready ()], which indicates that the caller should try
    again. For [Lean_thunk]. *)
val pause : int -> ready:(unit -> bool) -> unit

(** After [set_spinner spin], a domain waits for [ready ()] by calling
    [spin ready] where no task can yield. For [Lean_task]. *)
val set_spinner : ((unit -> bool) -> unit) @ portable -> unit

(** The number of references (taken and not yet put back) and thunks (being
    forced) held by the code running in this domain. [Lean_task] does not run
    the callbacks of dropped promises while this number is not zero, since they
    could wait indefinitely for one of these references or thunks. [Lean_task]
    gives the count to the running task. *)
val held : unit -> int @@ portable

(** Sets the count returned by [held]. *)
val set_held : int -> unit @@ portable

(** Records that a thunk is being forced. For [Lean_thunk]. *)
val hold : unit -> unit @@ portable

(** Records that a thunk is no longer being forced. *)
val release : unit -> unit @@ portable

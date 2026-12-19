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

(** Lean's references ([ST.Ref], [IO.Ref]). A reference that is shared (see
    [Lean_share]) is read and written atomically, and shares what is written
    to it. *)

(** A Lean reference: an [ST.Ref], and so an [IO.Ref]. *)
type t

(** A new reference that holds the value: [ST.Prim.mkRef]. *)
val make : Obj.t -> t @@ portable

(** The value of the reference: [ST.Prim.Ref.get]. *)
val get : t -> Obj.t

(** Empties the reference until [put] fills it again. Meanwhile [get],
    [take] and [swap] wait if the reference is shared, and end the program
    with Lean's internal panic "null reference read" if it is not. *)
val take : t -> Obj.t

(** Fills the reference, which does not wait: after a [take], this is how the
    reference is given back. *)
val put : t -> Obj.t -> unit @@ portable

(** Replaces the value of the reference, and returns the old one:
    [ST.Prim.Ref.swap]. *)
val swap : t -> Obj.t -> Obj.t

(** Performed by a task of the pool ([Lean_task]) that waits for what another
    task is doing, with no way to be told when it is done. *)
type _ Effect.t += Yield : unit Effect.t

(** Waits a little for another task, the more the longer the caller has waited:
    the argument counts the waits. Where no task can yield, it waits until
    [ready ()], when the caller is worth trying again. For [Lean_thunk]. *)
val pause : int -> ready:(unit -> bool) -> unit

(** Makes [spin ready] how a domain waits for [ready ()] where no task can
    yield. For [Lean_task]. *)
val set_spinner : ((unit -> bool) -> unit) @ portable -> unit

(** How many references (taken and not yet put back) and thunks (being
    forced) what runs on this domain holds. [Lean_task] does not run the
    callbacks of dropped promises while it is not zero: they could wait for one
    of these forever. It gives the count to the task that runs. *)
val held : unit -> int @@ portable

(** Sets the count that [held] gives. *)
val set_held : int -> unit @@ portable

(** For [Lean_thunk]: a thunk is being forced, and then no longer is. *)
val hold : unit -> unit @@ portable

(** A thunk is no longer being forced. *)
val release : unit -> unit @@ portable

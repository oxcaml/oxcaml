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

(** Lean's tasks, run by a pool of domains, and promises. What a task is given
    (a closure, the task it depends on, the value of a promise) is shared
    first: see [Lean_share]. *)

type 'a t

(** [init] starts the pool: until then a task runs where it is created. *)
val init : unit -> unit

(** Lets the tasks that are queued or running finish. It is also run when the
    program exits. *)
val finalize : unit -> unit @@ portable

(** To be called before [exit] where Lean would not wait for the tasks. *)
val exit_without_waiting : unit -> unit @@ portable

(** The priority that Lean's [Task.Priority] stands for. *)
val priority_of_nat : Obj.t -> int @@ portable

val pure : 'a -> 'a t @@ portable

val spawn : (unit -> 'a) -> priority:int -> 'a t @@ portable

(** With [sync], the function runs where the task that it waits for finishes.
*)
val map : ('a -> 'b) -> 'a t -> priority:int -> sync:bool -> 'b t

val bind : 'a t -> ('a -> 'b t) -> priority:int -> sync:bool -> 'b t

(** The same for functions that return [BaseIO] actions. *)
val map_io : ('a -> unit -> 'b) -> 'a t -> priority:int -> sync:bool -> 'b t

val bind_io :
  'a t -> ('a -> unit -> 'b t) -> priority:int -> sync:bool -> 'b t

(** Waits for the task, running it here if nothing has started it. An exception
    that the task raised is raised again. *)
val get : 'a t -> 'a

(** The value of the first of the tasks that has finished, waiting for one if
    need be. *)
val wait_any : 'a t list -> 'a

val finished : 'a t -> bool @@ portable

(** The value of a task that has finished, for [Lean_copy]. *)
val result : Obj.t t -> Obj.t @@ portable

val cancel : 'a t -> unit @@ portable

(** Whether the task being run has been cancelled. *)
val check_canceled : unit -> bool @@ portable

(** [IO.TaskState]: 0 if the task waits, 1 if it runs, 2 if it has finished. *)
val state : 'a t -> int @@ portable

type 'a promise

val new_promise : unit -> 'a promise

val resolve : 'a promise -> 'a -> unit @@ portable

(** The task of a promise, whose value is [None] if the promise is dropped
    before it is resolved. *)
val promise_result : 'a promise -> 'a option t @@ portable

(** The standard streams that a task has replaced, which go with the task from
    one domain to another. [Lean_io] makes and reads them: each is a
    [Lean_share.t] that only the task ever sees. *)
type streams =
  { input : Lean_share.t option;
    output : Lean_share.t option;
    error : Lean_share.t option
  }

val streams : unit -> streams @@ portable

val set_streams : streams -> unit @@ portable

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

(* The reasons why the mode crossing is sound are in the interface. *)
type value : value mod portable contended = { value : Lean_value.t }
[@@unboxed] [@@unsafe_allow_any_mode_crossing]

let carry value = { value }

let carried t = t.value

let to_value (x : 'a) = Lean_value.unsafe_from_obj (Obj.repr x)

let of_value (x : Lean_value.t) : 'a = Obj.obj (Lean_value.to_obj x)

(* The reasons why the mode crossing is sound are in the interface. *)
type fiber : value mod portable contended =
  { continuation : (unit, unit) Effect.Deep.continuation }
[@@unsafe_allow_any_mode_crossing]

let fiber continuation = { continuation }

let continuation fiber = fiber.continuation

type streams =
  { input : value option;
    output : value option;
    error : value option
  }

(* An extent is a number, so that a reference can record it with an atomic
   operation on an immediate value, which needs no call of the runtime. *)
type extent = int

let no_extent = 0

let extents = Atomic.make 1

let new_extent () = Atomic.fetch_and_add extents 1

(* The extents that have ended. An extent stays in the list, since nothing
   records when the last reference that was claimed with it is released. An
   extent is added only if its code held something when it stopped
   ([Lean_task_context.in_extent]). The list is therefore empty unless an
   OxCaml exception has left Lean code that held something, and it grows by one
   extent each time that this happens. *)
let ended : extent list Atomic.t = Atomic.make []

let rec end_extent extent =
  if extent <> no_extent
  then
    let old = Atomic.get ended in
    if not (Atomic.compare_and_set ended old (extent :: old))
    then end_extent extent

let extent_ended extent = List.mem extent (Atomic.get ended)

type priority =
  | Queued of int
  | Dedicated
  | Synchronous

type job =
  | Run of value
  | Map of
      { f : value;
        source : cell;
        io : bool
      }
  | Bind of
      { f : value;
        source : cell;
        io : bool
      }
  | Forward of cell

and stage =
  | Waiting of job
  | Running
  | Promised

and state =
  | Done of value
  | Failed of value
  | Pending of
      { stage : stage;
        dependents : dependent list
      }

and dependent =
  | Then of cell
  | Wake of waiter
  | Forget of registration

and item =
  | Start of cell
  | Resume of suspended

and suspended =
  { fiber : fiber;
    rank : int;
    current : cell option;
    streams : streams;
    held : int;
    extent : extent
  }

and waiter = { mutable waiting : (suspended * cell list) option [@atomic] }

and registration = { mutable pending : cell option [@atomic] }

and cell =
  { mark : Lean_mark.t;
        (* The first field, where [Lean_block.classify] looks for the mark.
           Nothing in this module reads it. *)
    mutable state : state; [@atomic]
    mutable canceled : bool; [@atomic]
    priority : priority
  }

let suspended ~fiber ~rank ~current ~streams ~held ~extent =
  { fiber; rank; current; streams; held; extent }

let priority_number = function
  | Queued priority -> priority
  | Dedicated -> Lean_task_scheduler.max_priority + 1
  | Synchronous -> -1

let create state ~priority =
  { mark = Lean_mark.task; state; canceled = false; priority }

let finished cell =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> true
  | Pending _ -> false

let result cell =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done value -> carried value
  | Failed exn -> raise (of_value (carried exn) : exn)
  | Pending { stage; _ } ->
    Lean_exit.internal_panic
      (Printf.sprintf
         "Lean_task.result: expected a finished task, found one that %s \
          (priority %d)"
         (match stage with
         | Waiting _ -> "is waiting for its turn or for another task"
         | Running -> "is running"
         | Promised -> "is a promise not yet resolved")
         (priority_number cell.priority))

(* Jobs *)

(* Applies [f], a Lean closure, to [x]. *)
let apply (f : value) (x : Lean_value.t) : Lean_value.t =
  (of_value (carried f) : Lean_value.t -> Lean_value.t) x

(* As [apply], for a closure that returns an [IO] action, which is then run. *)
let apply_io (f : value) (x : Lean_value.t) : Lean_value.t =
  (of_value (carried f) : Lean_value.t -> unit -> Lean_value.t) x ()

let ready = function
  | Run _ -> true
  | Map { source; _ } | Bind { source; _ } | Forward source -> finished source

type outcome =
  | Value of Lean_value.t
  | Task of cell

let perform_job = function
  | Run f -> Value (apply f (to_value ()))
  | Map { f; source; io = false } -> Value (apply f (result source))
  | Map { f; source; io = true } -> Value (apply_io f (result source))
  | Bind { f; source; io = false } -> Task (of_value (apply f (result source)))
  | Bind { f; source; io = true } ->
    Task (of_value (apply_io f (result source)))
  | Forward source -> Value (result source)

let job_name = function
  | Run _ -> "Task.spawn"
  | Map { io = false; _ } -> "Task.map"
  | Map { io = true; _ } -> "IO.mapTask"
  | Bind { io = false; _ } | Forward _ -> "Task.bind"
  | Bind { io = true; _ } -> "IO.bindTask"

let source_failure = function
  | Run _ -> None
  | Map { source; _ } | Bind { source; _ } | Forward source -> (
    match Atomic.Loc.get [%atomic.loc source.state] with
    | Failed exn -> Some exn
    | Done _ | Pending _ -> None)

(* The changes of state *)

let rec claim (cell : cell) =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ | Pending { stage = Running | Promised; _ } -> None
  | Pending { stage = Waiting job; dependents } as old ->
    if not (ready job)
    then None
    else if
      Atomic.Loc.compare_and_set [%atomic.loc cell.state] old
        (Pending { stage = Running; dependents })
    then Some job
    else claim cell

let rec add_dependent (source : cell) dependent =
  match Atomic.Loc.get [%atomic.loc source.state] with
  | Done _ | Failed _ -> Some dependent
  | Pending { stage; dependents } as old ->
    if
      Atomic.Loc.compare_and_set [%atomic.loc source.state] old
        (Pending { stage; dependents = dependent :: dependents })
    then None
    else add_dependent source dependent

let rec unlink (source : cell) waiter =
  match Atomic.Loc.get [%atomic.loc source.state] with
  | Done _ | Failed _ -> ()
  | Pending { stage; dependents } as old ->
    let other = function Wake w -> w != waiter | Then _ | Forget _ -> true in
    if not (List.for_all other dependents)
    then
      if
        not
          (Atomic.Loc.compare_and_set [%atomic.loc source.state] old
             (Pending { stage; dependents = List.filter other dependents }))
      then unlink source waiter

let rec forward (cell : cell) next =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> None
  | Pending { dependents; _ } as old ->
    if
      Atomic.Loc.compare_and_set [%atomic.loc cell.state] old
        (Pending { stage = Waiting (Forward next); dependents })
    then add_dependent next (Then cell)
    else forward cell next

let rec conclude (cell : cell) (final : state) =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> None
  | Pending { dependents; _ } as old ->
    (* The tasks that depend on [cell] are cancelled with it before any of them
       can be seen to be ready to run. *)
    if Atomic.Loc.get [%atomic.loc cell.canceled]
    then
      List.iter
        (function
          | Then next -> Atomic.Loc.set [%atomic.loc next.canceled] true
          | Wake _ | Forget _ -> ())
        dependents;
    if Atomic.Loc.compare_and_set [%atomic.loc cell.state] old final
    then Some dependents
    else conclude cell final

(* A task that is cancelled before it finishes passes the cancellation on to the
   tasks that depend on it ([conclude]). [conclude] reads [canceled] and then
   sets the final state, unless the state has changed in the meantime. [cancel]
   therefore replaces the state by an equal one once it has set [canceled], so
   that a concurrent [conclude] that read [canceled] too early tries again. *)
let rec cancel (cell : cell) =
  match Atomic.Loc.get [%atomic.loc cell.state] with
  | Done _ | Failed _ -> ()
  | Pending { stage; dependents } as old ->
    Atomic.Loc.set [%atomic.loc cell.canceled] true;
    (* [Sys.opaque_identity] prevents the compiler from using [old] as the new
       state, which must be a different block. *)
    let copy = Pending { stage = Sys.opaque_identity stage; dependents } in
    if not (Atomic.Loc.compare_and_set [%atomic.loc cell.state] old copy)
    then cancel cell

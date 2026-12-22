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

open Lean_task_cell

(* The state of a domain. The fields are atomic because [Domain.Safe.DLS.get]
   returns the record as contended, although only the domain that owns it reads
   and writes it. *)
type domain =
  { mutable in_pool : bool; [@atomic]
    mutable dedicated : bool; [@atomic]
    mutable asleep : bool [@atomic]
  }

(* The state of the code that a thread is running. The threads of a domain run
   different code, and each may be inside a task of its own, so the state is
   kept for each thread. The fields are atomic because [Domain.Safe.TLS.get]
   returns the record as contended, although only the thread that owns it reads
   and writes it. *)
type t =
  { mutable current : cell option; [@atomic]
    mutable streams : streams; [@atomic]
    mutable in_fiber : bool; [@atomic]
    mutable held : int; [@atomic]
    mutable extent : extent [@atomic]
  }

let no_streams = { input = None; output = None; error = None }

(* Creates the state of a thread. *)
let state_key =
  Domain.Safe.TLS.new_key (fun () ->
      { current = None;
        streams = no_streams;
        in_fiber = false;
        held = 0;
        extent = no_extent
      })

(* The thread that runs the exit functions of its domain has left the code that
   it was running, which can therefore no longer release what it held. That code
   is the body of the domain, or everything below a call of [exit]. The extent
   of that code ends, and the functions that are still to run get another:
   a function registered with [at_exit] may run Lean code. *)
let leave_code_at_exit () =
  let context = Domain.Safe.TLS.get state_key in
  let extent = Atomic.Loc.exchange [%atomic.loc context.extent] no_extent in
  if Atomic.Loc.exchange [%atomic.loc context.held] 0 > 0
  then end_extent extent

let domain_key =
  Domain.Safe.DLS.new_key (fun () ->
      Domain.Safe.at_exit leave_code_at_exit;
      { in_pool = false; dedicated = false; asleep = false })

(* The key through which the state of a thread is read. Its initialiser returns
   the record of [state_key], once the state of the domain exists and
   [leave_code_at_exit] is therefore registered. [leave_code_at_exit] cannot use
   this key, whose initialiser registers it. *)
let key =
  Domain.Safe.TLS.new_key (fun () ->
      ignore (Domain.Safe.DLS.get domain_key : domain);
      (Domain.Safe.TLS.get state_key : t))

(* The result must not be kept across anything that may wait, since the task may
   continue in another domain. *)
let get () = Domain.Safe.TLS.get key

let domain () = Domain.Safe.DLS.get domain_key

let current () = Atomic.Loc.get [%atomic.loc (get ()).current]

let set_current cell = Atomic.Loc.set [%atomic.loc (get ()).current] cell

let exchange_current cell =
  Atomic.Loc.exchange [%atomic.loc (get ()).current] cell

let streams () = Atomic.Loc.get [%atomic.loc (get ()).streams]

let set_streams streams = Atomic.Loc.set [%atomic.loc (get ()).streams] streams

let in_fiber () = Atomic.Loc.get [%atomic.loc (get ()).in_fiber]

let in_pool () = Atomic.Loc.get [%atomic.loc (domain ()).in_pool]

let enter_pool () = Atomic.Loc.set [%atomic.loc (domain ()).in_pool] true

let dedicated () = Atomic.Loc.get [%atomic.loc (domain ()).dedicated]

let set_dedicated () = Atomic.Loc.set [%atomic.loc (domain ()).dedicated] true

let fall_asleep () = Atomic.Loc.exchange [%atomic.loc (domain ()).asleep] true

let wake_up () = Atomic.Loc.set [%atomic.loc (domain ()).asleep] false

(* The count of held references and thunks has a cost, which should be removed.
   Every [take] and [put] of a reference looks up the state of the thread and
   updates the count, as does every forcing of a thunk. This includes every
   [modify] and [modifyGet] of a reference. A [take] and [put] of a reference in
   a loop takes 8.9 ns instead of 4.4 ns. The count is also only as accurate as
   the pairing of [take] with [put]. Code that takes a reference and never puts
   it back leaves the count raised, and waits on that thread then run no
   callbacks. *)

let held () = Atomic.Loc.get [%atomic.loc (get ()).held]

let hold () = Atomic.Loc.incr [%atomic.loc (get ()).held]

(* The running code is given an extent when it first takes a reference. Most
   tasks take none, and so do not write to the counter of the extents, which
   every domain shares. *)
let hold_in_extent () =
  let context = get () in
  Atomic.Loc.incr [%atomic.loc context.held];
  let extent = Atomic.Loc.get [%atomic.loc context.extent] in
  if extent != no_extent
  then extent
  else
    let extent = new_extent () in
    Atomic.Loc.set [%atomic.loc context.extent] extent;
    extent

let release () =
  let context = get () in
  if Atomic.Loc.get [%atomic.loc context.held] > 0
  then Atomic.Loc.decr [%atomic.loc context.held]

(* A task may leave its body while it holds something. An OxCaml exception,
   raised by an OxCaml function that Lean code called, may have left a [modify]
   between its [take] and its [put]. The body can then no longer release what
   it took, so its extent is recorded as ended. The extent of a body that
   returns is not: Lean code that calls the unsafe [ST.Ref.take] may leave the
   [put] to another task. The function runs on the stack of this thread, where
   the count would otherwise stay raised for the code that continues here. A
   task in a fiber may end in another domain than the one in which it started:
   [slice] then restores the state of the thread that ran it last.

   A field is written only if it changes, since a write to an atomic field
   costs much more than a read. The extent rarely changes: the code that starts
   a task has one only if it has taken a reference, and so has the task when it
   ends. *)
let in_extent f =
  let context = get () in
  let held = Atomic.Loc.get [%atomic.loc context.held] in
  let outer = Atomic.Loc.get [%atomic.loc context.extent] in
  if outer != no_extent
  then Atomic.Loc.set [%atomic.loc context.extent] no_extent;
  let returned = ref false in
  let leave () =
    let context = get () in
    let extent = Atomic.Loc.get [%atomic.loc context.extent] in
    if extent != outer then Atomic.Loc.set [%atomic.loc context.extent] outer;
    let now = Atomic.Loc.get [%atomic.loc context.held] in
    if now <> held
    then (
      if (not !returned) && now > held then end_extent extent;
      Atomic.Loc.set [%atomic.loc context.held] held)
  in
  Lean_exn.protect ~finally:leave (fun () ->
      let result = f () in
      returned := true;
      result)

let slice (resumed : suspended option) f =
  let context = get () in
  let current = Atomic.Loc.get [%atomic.loc context.current] in
  let streams = Atomic.Loc.get [%atomic.loc context.streams] in
  let in_fiber = Atomic.Loc.get [%atomic.loc context.in_fiber] in
  let held = Atomic.Loc.get [%atomic.loc context.held] in
  let extent = Atomic.Loc.get [%atomic.loc context.extent] in
  (match resumed with
  | None ->
    Atomic.Loc.set [%atomic.loc context.streams] no_streams;
    Atomic.Loc.set [%atomic.loc context.held] 0
  | Some suspended ->
    Atomic.Loc.set [%atomic.loc context.current] suspended.current;
    Atomic.Loc.set [%atomic.loc context.streams] suspended.streams;
    Atomic.Loc.set [%atomic.loc context.held] suspended.held;
    Atomic.Loc.set [%atomic.loc context.extent] suspended.extent);
  Atomic.Loc.set [%atomic.loc context.in_fiber] true;
  let restore () =
    Atomic.Loc.set [%atomic.loc context.current] current;
    Atomic.Loc.set [%atomic.loc context.streams] streams;
    Atomic.Loc.set [%atomic.loc context.in_fiber] in_fiber;
    Atomic.Loc.set [%atomic.loc context.held] held;
    Atomic.Loc.set [%atomic.loc context.extent] extent
  in
  Lean_exn.protect ~finally:restore f

let without_streams f =
  let streams = streams () in
  set_streams no_streams;
  Lean_exn.protect ~finally:(fun () -> set_streams streams) f

let suspended continuation ~priority =
  let context = get () in
  Lean_task_cell.suspended ~fiber:(fiber continuation) ~rank:priority
    ~current:(Atomic.Loc.get [%atomic.loc context.current])
    ~streams:(Atomic.Loc.get [%atomic.loc context.streams])
    ~held:(Atomic.Loc.get [%atomic.loc context.held])
    ~extent:(Atomic.Loc.get [%atomic.loc context.extent])

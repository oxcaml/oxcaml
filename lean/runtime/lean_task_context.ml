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
    mutable held : int [@atomic]
  }

let no_streams = { input = None; output = None; error = None }

let domain_key =
  Domain.Safe.DLS.new_key (fun () ->
      { in_pool = false; dedicated = false; asleep = false })

let key =
  Domain.Safe.TLS.new_key (fun () ->
      { current = None; streams = no_streams; in_fiber = false; held = 0 })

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

let release () =
  let context = get () in
  if Atomic.Loc.get [%atomic.loc context.held] > 0
  then Atomic.Loc.decr [%atomic.loc context.held]

let slice (resumed : suspended option) f =
  let context = get () in
  let current = Atomic.Loc.get [%atomic.loc context.current] in
  let streams = Atomic.Loc.get [%atomic.loc context.streams] in
  let in_fiber = Atomic.Loc.get [%atomic.loc context.in_fiber] in
  let held = Atomic.Loc.get [%atomic.loc context.held] in
  (match resumed with
  | None ->
    Atomic.Loc.set [%atomic.loc context.streams] no_streams;
    Atomic.Loc.set [%atomic.loc context.held] 0
  | Some suspended ->
    Atomic.Loc.set [%atomic.loc context.current] suspended.current;
    Atomic.Loc.set [%atomic.loc context.streams] suspended.streams;
    Atomic.Loc.set [%atomic.loc context.held] suspended.held);
  Atomic.Loc.set [%atomic.loc context.in_fiber] true;
  let restore () =
    Atomic.Loc.set [%atomic.loc context.current] current;
    Atomic.Loc.set [%atomic.loc context.streams] streams;
    Atomic.Loc.set [%atomic.loc context.in_fiber] in_fiber;
    Atomic.Loc.set [%atomic.loc context.held] held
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

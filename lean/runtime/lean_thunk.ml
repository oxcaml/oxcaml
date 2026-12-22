(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(* Lean's thunks.

   The closure of a thunk is run by the first domain to claim the thunk, and is
   not run again once it has returned a value. As in Lean's runtime, any other
   domain that needs the value while the closure is running waits for it. *)

type 'a state =
  | Delayed of (unit -> 'a)
  | Forcing
  | Value of 'a

type 'a t =
  { mark : Lean_mark.t; [@warning "-unused-field"]
        (* The first field, where [Lean_block.classify] looks for the mark. *)
    mutable state : 'a state [@atomic]
  }

let make f = { mark = Lean_mark.thunk; state = Delayed f }

let pure value = { mark = Lean_mark.thunk; state = Value value }

(* Runs the closure [f] of [t], whose state was [delayed] and which the caller
   has claimed. *)
let run t f delayed =
  Lean_task.hold ();
  match f () with
  | value ->
    Lean_task.release ();
    Atomic.Loc.set [%atomic.loc t.state] (Value value);
    value
  | exception exn ->
    Lean_task.release ();
    Atomic.Loc.set [%atomic.loc t.state] delayed;
    raise exn

let rec force_slow t spins =
  match Atomic.Loc.get [%atomic.loc t.state] with
  | Value value -> value
  | Forcing ->
    Lean_task.pause spins ~ready:(fun () ->
        match Atomic.Loc.get [%atomic.loc t.state] with
        | Forcing -> false
        | Value _ | Delayed _ -> true);
    force_slow t (spins + 1)
  | Delayed f as delayed ->
    if Atomic.Loc.compare_and_set [%atomic.loc t.state] delayed Forcing
    then run t f delayed
    else force_slow t spins

(* The first attempt is inlined in the caller, as in [Lean_ref]. A thunk that
   has no value yet is forced out of line. *)
let[@inline] force t =
  match Atomic.Loc.get [%atomic.loc t.state] with
  | Value value -> value
  | Forcing | Delayed _ -> force_slow t 0

let evaluated t =
  match Atomic.Loc.get [%atomic.loc t.state] with
  | Value value -> Some value
  | Forcing | Delayed _ -> None

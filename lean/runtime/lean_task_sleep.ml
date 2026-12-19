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

type place = int

let pool : place = 0

let done_ : place = 1

(* The domain is in a blocking section while it waits for the mutex, so that the
   other domains can collect in the meantime (see [lean_spawn.c]). *)
external lock : place -> unit @@ portable = "lean_sleep_lock"

external unlock : place -> unit @@ portable = "lean_sleep_unlock"

external wait : place -> int -> unit @@ portable = "lean_sleep_wait"

external signal : place -> unit @@ portable = "lean_sleep_signal"

external broadcast : place -> unit @@ portable = "lean_sleep_broadcast"

external reraise : exn -> 'a @@ portable = "%reraise"

(* Written as [Mutex.protect] is. The function is not inlined, so that the
   optimiser cannot move code that polls, such as an allocation, to a point
   where the mutex is held. [unlock] does not poll. *)
let[@inline never] with_lock place f =
  lock place;
  match f () with
  | result ->
    unlock place;
    result
  | exception exn ->
    unlock place;
    reraise exn

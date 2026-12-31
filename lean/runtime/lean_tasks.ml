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

(*= OxCaml-Written-By: ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* Tasks and promises: see [Lean_task]. As in Lean, a program calls
   [lean_init_task_manager] once its modules are initialised, and tasks run
   where they are created until it does. *)

open Lean_prim

let lean_init_task_manager = Lean_task.init

let lean_finalize_task_manager = Lean_task.finalize

let lean_task_pure (value : 'a) : 'a Lean_task.t = Lean_task.pure value

let[@inline] priority (prio : Lean_nat.nat) = Lean_task.priority_of_nat prio

let[@inline] sync (flag : int#) = tag flag <> 0

let lean_task_spawn (f : unit -> 'a) prio =
  Lean_task.spawn f ~priority:(priority prio)

let lean_task_get = Lean_task.get

let lean_task_get_own = Lean_task.get

let lean_task_map f t prio flag =
  Lean_task.map f t ~priority:(priority prio) ~sync:(sync flag)

let lean_task_bind t f prio flag =
  Lean_task.bind t f ~priority:(priority prio) ~sync:(sync flag)

let lean_io_as_task (act : unit -> 'a) prio =
  Lean_task.spawn act ~priority:(priority prio)

let lean_io_map_task f t prio flag =
  Lean_task.map_io f t ~priority:(priority prio) ~sync:(sync flag)

let lean_io_bind_task t f prio flag =
  Lean_task.bind_io t f ~priority:(priority prio) ~sync:(sync flag)

let lean_io_wait = Lean_task.get

let lean_io_wait_any = Lean_task.wait_any

let lean_io_cancel = Lean_task.cancel

let lean_io_get_task_state t = untag (Lean_task.state t)

let lean_io_promise_new = Lean_task.new_promise

let lean_io_promise_resolve value promise = Lean_task.resolve promise value

let lean_io_promise_result_opt = Lean_task.promise_result

let lean_io_check_canceled () =
  untag (Bool.to_int (Lean_task.check_canceled ()))

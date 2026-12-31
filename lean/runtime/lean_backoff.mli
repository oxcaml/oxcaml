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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

@@ portable

(** Waiting for a condition that cannot notify the waiter: a monotonic clock, a
    short pause, and a wait that lengthens each time it is repeated. *)

(** The time on a monotonic clock, in nanoseconds, as an unsigned 64-bit number
    (see [lean_platform.c]). [Unix] provides no such clock. *)
external monotonic_nanos : unit -> (int64[@unboxed])
  = "lean_monotonic_nanos_bytecode" "lean_monotonic_nanos"

(** The time on the same clock, in nanoseconds, for computing intervals, which
    fit in an [int]. *)
val now : unit -> int

(** Sleeps for 50 microseconds, so that another thread can run. *)
val pause : unit -> unit

(** Calls [pause ()] until [ready ()]. *)
val spin_until : (unit -> bool) -> unit

(** The first wait of a domain that waits repeatedly for a condition that only a
    collection can bring about: a hundredth of a second, in nanoseconds. *)
val first_wait : int

(** The longest such wait: a second, in nanoseconds. *)
val longest_wait : int

(** The wait that follows a wait of the given length: twice as long, up to
    [longest_wait]. *)
val next_wait : int -> int

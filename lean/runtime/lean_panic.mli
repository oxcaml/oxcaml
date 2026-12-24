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

(*= OxCaml-Written-By: ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Panics, [sorry] and Lean's debugging functions. This module is included in
    [Lean_runtime], which describes how its functions are called. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** The value of a resolved promise: [IO.Option.getOrBlock!]. If the promise was
    dropped before it was resolved, this panics, then aborts if
    [LEAN_ABORT_ON_PANIC] is set and otherwise blocks indefinitely. *)
val lean_option_get_or_block : Lean_value.t option -> Lean_value.t

(** Reports a panic with the given message, followed by a backtrace unless
    [LEAN_BACKTRACE] is [0], as Lean's [lean_panic_fn] does. If
    [LEAN_ABORT_ON_PANIC] is set, standard output is flushed, the report goes to
    the standard error of the process and the program aborts. Otherwise the
    report goes to Lean's standard error, and the default given as the first
    argument is returned. *)
val lean_panic_fn : 'a -> string -> 'a

(** The same as [lean_panic_fn]: [panicCore]. *)
val lean_panic_fn_borrowed : 'a -> string -> 'a

(** Ends the program with an internal panic, for code that executes a [sorry]:
    [sorryAx]. *)
val lean_sorry : lean_bool -> 'a

(** Prints a message on Lean's standard error, then returns the result of the
    closure: [dbgTrace]. *)
val lean_dbg_trace : string -> (unit -> 'a) -> 'a

(** Returns its second argument without printing anything: [dbgTraceIfShared].
    Without reference counts, no value is known to be shared. *)
val lean_dbg_trace_if_shared : string -> 'a -> 'a

(** Prints a backtrace of the OxCaml frames, then returns the result of the
    closure: [dbgStackTrace]. The backtrace goes to Lean's standard error, or to
    the standard error of the process if [LEAN_ABORT_ON_PANIC] is set. *)
val lean_dbg_stack_trace : (unit -> 'a) -> 'a

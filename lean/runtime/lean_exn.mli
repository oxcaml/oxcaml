(*= OxCaml-Written-By: ai:fable-5.2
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

@@ portable

(** Running code that may raise an exception. *)

(** [protect ~finally f] runs [f ()] and then [finally ()], whether or not [f]
    raises. An exception raised by [f] is raised again with its backtrace.
    [finally] must not raise. *)
val protect : finally:(unit -> unit) -> (unit -> 'a) -> 'a

(** Runs the function. A stack overflow in it ends the program, as Lean does
    when the stack of any thread overflows ([Lean_exit.stack_overflow]). Any
    other asynchronous exception that the function raises, such as [Sys.Break]
    from a finaliser or a signal handler, is raised by this function as an
    ordinary exception. The body of each domain that the scheduler creates is
    run in this way. *)
val with_async_exns : (unit -> unit) -> unit

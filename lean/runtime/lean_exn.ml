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

external reraise : exn -> 'a @@ portable = "%reraise"

let protect ~finally f =
  match f () with
  | result ->
    finally ();
    result
  | exception exn ->
    finally ();
    reraise exn

(* A stack overflow is an asynchronous exception, which can only be caught by a
   handler installed by [Sys.with_async_exns]. Such a handler covers the whole
   domain, whichever fiber it is running.

   The standard library does not state that [Sys.with_async_exns] may be used
   from any domain. It may, since it only installs a handler on the stack of the
   calling domain. *)
let catch_async_exns : ((unit -> unit) -> unit) @ portable =
  Obj.magic_portable Sys.with_async_exns

let with_async_exns body =
  match catch_async_exns body with
  | () -> ()
  | exception Stack_overflow -> Lean_exit.stack_overflow ()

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

(** Lean's thunks. The closure of a thunk is run by the domain that first claims
    the thunk, and is not run again once it has returned a value. Any other
    domain that needs the value while the closure is running waits for it. If
    the closure raises an exception, the next [force] runs it again. *)

(** A Lean [Thunk] whose value has type ['a]. *)
type 'a t

(** Creates a thunk whose value is computed by the closure: [Thunk.mk]. *)
val make : (unit -> 'a) -> 'a t @@ portable

(** Creates a thunk with the given value: [Thunk.pure]. *)
val pure : 'a -> 'a t @@ portable

(** The value of the thunk: [Thunk.get]. The closure of the thunk computes the
    value if it has not been computed yet. *)
val force : 'a t -> 'a

(** The value, if it has been computed. *)
val evaluated : 'a t -> 'a option @@ portable

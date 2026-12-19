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

(** Lean's thunks. The closure of a thunk is run by the domain that first
    claims it, and once it has returned a value it is not run again; any other
    domain that wants the value meanwhile waits for it. If the closure raises,
    the next [force] runs it again. *)

(** A Lean [Thunk] whose value has type ['a]. *)
type 'a t

(** A thunk whose value the closure computes: [Thunk.mk]. *)
val make : (unit -> 'a) -> 'a t @@ portable

(** A thunk whose value is given: [Thunk.pure]. *)
val pure : 'a -> 'a t @@ portable

(** The value of the thunk, computed by its closure if it has not been yet:
    [Thunk.get]. *)
val force : 'a t -> 'a

(** The value, if it has been computed. *)
val evaluated : 'a t -> 'a option @@ portable

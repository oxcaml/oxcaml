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

(** Lean's [Runtime.deepCopy]. Returns a copy of everything reachable from a
    value. The copy preserves the sharing of objects in the original and has no
    object in common with it, with one exception. If a thunk or task is
    reachable from its own value through a second thunk or task whose value is
    the first one itself, the copy of the second one contains the original of
    the first (see [Runtime.deepCopy] in lean/doc/LEAN-SEMANTIC-DIFFERENCES.md).
    Blocks of the representation that are not objects, such as marks and the
    leaf of an empty array, are shared. The error describes what could not be
    copied: a reference, an external object, a thunk or task that has no value,
    or a promise that has not been resolved. *)
val copy : Lean_value.t -> (Lean_value.t, string) result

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

(** Lean's [Runtime.deepCopy]: a copy of everything reachable from a value,
    which has no block in common with it and the same sharing within. The error
    says what could not be copied (a reference, an external object, a thunk or a
    task that has no value yet). *)
val copy : Obj.t -> (Obj.t, string) result

(** Lean's [ShareCommon.shareCommon]: the value, with every two equal
    constructors, arrays, strings or numbers within it made the same block,
    except that two equal constructors with a [Float32] field may stay distinct
    (the unused half of the field's word can differ). Closures, thunks, tasks,
    references and external objects are kept as they are and not looked into. *)
val share_common : Obj.t -> Obj.t

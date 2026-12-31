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

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

@@ portable

(** Finding the objects that the program has dropped. Lean frees an object, and
    acts on that, as soon as the last reference to it is dropped. Here a
    collection finds that the object is unreachable. A registry records the
    objects to watch, and the functions below it limit how often the runtime
    collects for this purpose. *)

(** Objects that may be dropped, each with a value of type ['a] to act on once
    the object has been dropped. The registry refers to an object by a weak
    pointer. Once a collection has found an object unreachable, any domain can
    see that its weak pointer is empty, whereas the finaliser of the object is
    run by the domain that created it, at its next poll. *)
type 'a registry : value mod portable contended with 'a

(** Creates an empty registry. [register] reports that a sweep is due if the
    registry had, before the new entry, more than twice as many entries as after
    the last sweep, or than twice [min_sweep] if that is larger. The count of
    entries is approximate while a sweep runs. On average, the registration of
    each object therefore pays for examining a bounded number of others. *)
val registry : min_sweep:int -> 'a registry

(** [register registry ~owner contents] adds the object [owner] to the registry.
    Returns whether a sweep of the registry is due. *)
val register : 'a registry -> owner:Obj.t -> 'a -> bool

(** [sweep registry keep] calls [keep contents ~reachable] once for each entry,
    where [reachable] is whether the last collection found the object of the
    entry reachable. The entries for which [keep] returns [false] are removed
    from the registry. *)
val sweep : 'a registry -> ('a -> reachable:bool -> bool) -> unit

(** Runs a full collection and then [after ()], which acts on the objects that
    the collection found unreachable. *)
val collect : after:(unit -> unit) -> unit

(** Calls [collect ~after] if no collection run by this module is in progress
    and if, since the last one ended, at least [wait] nanoseconds and ten times
    its duration have passed. Its duration is the elapsed time or, if longer,
    the processor time that the program used during the collection and [after].
    These collections therefore take at most about a tenth of the time, and of
    one processor, and never overlap. [collect] itself is not limited in this
    way. Returns whether a collection was run. *)
val collect_after : wait:int -> after:(unit -> unit) -> bool

(** [collect_after], at most once every hundredth of a second. *)
val collect_if_due : after:(unit -> unit) -> bool

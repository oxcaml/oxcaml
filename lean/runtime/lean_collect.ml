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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* Registries *)

type owner : value mod portable contended = { pointer : Obj.t Weak.t }
[@@unsafe_allow_any_mode_crossing
  "The weak pointer is set before the entry is published, and only checked\n\
  \   afterwards, which any domain may do."]

type 'a entry =
  { owner : owner;
    contents : 'a
  }

type 'a registry =
  { entries : 'a entry list Atomic.t;
    registered : int Atomic.t; (* The number of entries, or close to it. *)
    swept : int Atomic.t;
        (* The number of entries when the registry was last swept. *)
    min_sweep : int
  }

let registry ~min_sweep =
  { entries = Atomic.make [];
    registered = Atomic.make 0;
    swept = Atomic.make 0;
    min_sweep
  }

let sweep t keep =
  let all = Atomic.exchange t.entries [] in
  let kept =
    List.filter
      (fun entry ->
        keep entry.contents ~reachable:(Weak.check entry.owner.pointer 0))
      all
  in
  (* The entries registered during the sweep are added to the kept ones, rather
     than the other way round, because only the former are copied. *)
  let rec put_back kept =
    if not (Atomic.compare_and_set t.entries [] kept)
    then put_back (List.rev_append (Atomic.exchange t.entries []) kept)
  in
  put_back kept;
  let count = List.length kept in
  Atomic.set t.registered count;
  Atomic.set t.swept count

let register t ~owner contents =
  let pointer = Weak.create 1 in
  Weak.set pointer 0 (Some owner);
  let entry = { owner = { pointer }; contents } in
  let rec push () =
    let old = Atomic.get t.entries in
    if not (Atomic.compare_and_set t.entries old (entry :: old)) then push ()
  in
  push ();
  Atomic.fetch_and_add t.registered 1
  > 2 * Int.max t.min_sweep (Atomic.get t.swept)

(* Collections *)

(* When the last collection ended and how long it took, in nanoseconds. The
   duration is the elapsed time or, if it is longer, the processor time used by
   the program during the collection, as it is when many domains take part in
   the collection. *)
let last_collection = Atomic.make (0, 0)

(* The number of collections running. A collection that is due only to the
   passage of time ([collect_after]) starts only when no other is running, and
   claims this counter. *)
let collecting = Atomic.make 0

(* Runs a collection that [collecting] already counts, and removes it from the
   count when it is over, even if a finaliser raises an exception during the
   collection. *)
let collect_claimed ~after =
  Fun.protect
    ~finally:(fun () -> Atomic.decr collecting)
    (fun () ->
      Lean_exn.with_async_exns (fun () ->
          let start = Lean_backoff.now () in
          let start_cpu = Sys.time () in
          Gc.full_major ();
          after ();
          let stop = Lean_backoff.now () in
          let cpu = Float.to_int ((Sys.time () -. start_cpu) *. 1e9) in
          Atomic.set last_collection (stop, Int.max cpu (stop - start))))

let collect ~after =
  Atomic.incr collecting;
  collect_claimed ~after

let collect_after ~wait ~after =
  if Atomic.compare_and_set collecting 0 1
  then
    let ended, took = Atomic.get last_collection in
    if Lean_backoff.now () - ended >= Int.max wait (10 * took)
    then (
      collect_claimed ~after;
      true)
    else (
      Atomic.decr collecting;
      false)
  else false

let collect_if_due ~after = collect_after ~wait:Lean_backoff.first_wait ~after

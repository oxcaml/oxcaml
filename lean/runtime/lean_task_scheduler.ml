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

(* A queue of items. *)
type 'a queue =
  { front : 'a list; (* The items that leave first, in that order. *)
    back : 'a list (* The other items, the most recently added first. *)
  }

type 'a t =
  { queues : 'a queue list; (* By priority, the highest first. *)
    queued : int;
    workers : int; (* The domains of the pool. *)
    idle : int; (* Those not running a task. *)
    blocked : int;
        (* Workers asleep inside a task that could not be suspended. *)
    dedicated_domains : int; (* The domains created for dedicated tasks. *)
    dedicated_running : int; (* Those whose task is not asleep in a wait. *)
    delayed : 'a queue;
        (* Dedicated tasks that the first of those domains to finish its task
           will run. *)
    worker_limit : int;
    shutting_down : bool
  }

let max_priority = 8

let workers_of_string string =
  let length = String.length string in
  let rec skip i =
    if
      i < length
      && (Char.equal string.[i] ' '
         || (string.[i] >= '\t' && string.[i] <= '\r'))
    then skip (i + 1)
    else i
  in
  let start = skip 0 in
  let negative = start < length && Char.equal string.[start] '-' in
  let signed = negative || (start < length && Char.equal string.[start] '+') in
  (* [n] is the negation of the number read so far, since the range of [long]
     extends further below zero than above it. *)
  let rec digits i n =
    if i < length && string.[i] >= '0' && string.[i] <= '9'
    then
      let digit = Int64.of_int (Char.code string.[i] - Char.code '0') in
      let fits =
        Int64.compare n (Int64.div (Int64.add Int64.min_int digit) 10L) >= 0
      in
      digits (i + 1)
        (if fits then Int64.sub (Int64.mul n 10L) digit else Int64.min_int)
    else n
  in
  let n = digits (if signed then start + 1 else start) 0L in
  let n =
    if negative
    then n
    else if Int64.equal n Int64.min_int
    then Int64.max_int
    else Int64.neg n
  in
  Int64.to_int (Int64.logand n 0xFFFF_FFFFL)

let max_workers =
  match Sys.getenv_opt "LEAN_NUM_THREADS" with
  | Some string -> workers_of_string string
  | None ->
    max 1 ((Domain.recommended_domain_count [@alert "-use_multicore"]) () - 1)

let max_domains = Domain.max_domain_count [@alert "-use_multicore"]

let hard_worker_limit = Int.min 96 (max_domains - 1)

let dedicated_limit =
  let reserved = Int.min max_workers 8 in
  Int.max (Int.min 1 (max_domains - 2)) (max_domains - 1 - reserved)

(* A function, since a polymorphic constant could not be used by a portable
   function. *)
let no_items () = { front = []; back = [] }

let create () =
  { queues = List.init (max_priority + 1) (fun _ -> no_items ());
    queued = 0;
    workers = 0;
    idle = 0;
    blocked = 0;
    dedicated_domains = 0;
    dedicated_running = 0;
    delayed = no_items ();
    worker_limit = hard_worker_limit;
    shutting_down = false
  }

let queued s = s.queued

let workers s = s.workers

let dedicated_running s = s.dedicated_running

let worker_limit s = s.worker_limit

let shutting_down s = s.shutting_down

let running s = s.workers - s.idle - s.blocked

let at_capacity s ~resolving = running s - resolving >= max_workers

let quiet s = s.queued = 0 && running s = 0 && s.dedicated_running = 0

let has_room s = s.workers + s.dedicated_domains < max_domains

let needs_help s =
  s.queued > 0 && s.idle = 0 && s.workers >= s.worker_limit && running s = 0

let push queue item ~first =
  if first
  then { queue with front = item :: queue.front }
  else { queue with back = item :: queue.back }

let pop queue =
  match queue.front, queue.back with
  | item :: front, _ -> Some (item, { queue with front })
  | [], [] -> None
  | [], (_ :: _ as back) -> (
    match List.rev back with
    | item :: front -> Some (item, { front; back = [] })
    | [] -> None)

let rec pop_first = function
  | [] -> None
  | queue :: queues -> (
    match pop queue with
    | Some (item, queue) -> Some (item, queue :: queues)
    | None ->
      Option.map
        (fun (item, queues) -> item, queue :: queues)
        (pop_first queues))

let enqueued s item ~priority ~first =
  let index = Int.max 0 (max_priority - priority) in
  { s with
    queues =
      List.mapi
        (fun i q -> if i = index then push q item ~first else q)
        s.queues;
    queued = s.queued + 1
  }

type enqueue_action =
  | Run_in_caller
  | Wake_worker
  | Spawn_worker
  | Ask_for_help
  | No_action

let call_worker s ~pending ~resolving =
  if pending = 0
  then s, No_action
  else if s.idle >= pending
  then s, Wake_worker
  else if
    s.workers - s.blocked - resolving < max_workers
    && s.workers < s.worker_limit
  then { s with workers = s.workers + 1; idle = s.idle + 1 }, Spawn_worker
  else if s.idle > 0
  then s, Wake_worker
  else if needs_help s
  then s, Ask_for_help
  else s, No_action

let call_resolver s =
  if s.idle > 0
  then s, Wake_worker
  else if s.workers < s.worker_limit
  then { s with workers = s.workers + 1; idle = s.idle + 1 }, Spawn_worker
  else s, No_action

let enqueue s item ~priority ~first ~resolving =
  if s.worker_limit = 0
  then s, Run_in_caller
  else
    let s = enqueued s item ~priority ~first in
    call_worker s ~pending:s.queued ~resolving

let worker_not_spawned s =
  let left = s.workers - 1 in
  let idle = s.idle - 1 in
  { s with workers = left; idle; worker_limit = left }, left

let allow_spawns s = { s with worker_limit = hard_worker_limit }

let take s ~resolving =
  if s.queued = 0 || at_capacity s ~resolving
  then s, None
  else
    match pop_first s.queues with
    | None -> s, None
    | Some (item, queues) ->
      { s with queues; queued = s.queued - 1; idle = s.idle - 1 }, Some item

let take_queued s =
  match pop_first s.queues with
  | None -> s, None
  | Some (item, queues) -> { s with queues; queued = s.queued - 1 }, Some item

let worker_busy s = { s with idle = s.idle - 1 }

let worker_idle s = { s with idle = s.idle + 1 }

type 'a block_action =
  | Run_instead of 'a
  | Wake_idle_worker
  | Spawn_extra_worker
  | Sleep

let block s =
  let blocked = { s with blocked = s.blocked + 1 } in
  if s.queued = 0
  then blocked, Sleep
  else if s.idle > 0
  then blocked, Wake_idle_worker
  else if s.workers < s.worker_limit
  then
    ( { blocked with workers = s.workers + 1; idle = s.idle + 1 },
      Spawn_extra_worker )
  else if needs_help blocked
  then
    match pop_first s.queues with
    | Some (item, queues) ->
      { s with queues; queued = s.queued - 1 }, Run_instead item
    | None -> blocked, Sleep
  else blocked, Sleep

let unblock s = { s with blocked = s.blocked - 1 }

type dedicated_action =
  | Spawn_domain
  | Delay
  | Queue_in_pool

let start_dedicated s item =
  if s.dedicated_domains < dedicated_limit
  then
    ( { s with
        dedicated_domains = s.dedicated_domains + 1;
        dedicated_running = s.dedicated_running + 1
      },
      Spawn_domain )
  else if s.dedicated_domains > 0
  then { s with delayed = push s.delayed item ~first:false }, Delay
  else s, Queue_in_pool

let dedicated_ended s =
  { s with
    dedicated_domains = s.dedicated_domains - 1;
    dedicated_running = s.dedicated_running - 1
  }

let dedicated_not_spawned s item =
  let s = dedicated_ended s in
  let delayed = push s.delayed item ~first:false in
  if s.dedicated_domains > 0
  then { s with delayed }, []
  else { s with delayed = no_items () }, delayed.front @ List.rev delayed.back

let next_delayed s =
  match pop s.delayed with
  | Some (item, delayed) -> { s with delayed }, Some item
  | None -> dedicated_ended s, None

let take_delayed s chosen =
  let among = List.exists chosen in
  if among s.delayed.front || among s.delayed.back
  then
    let others = List.filter (fun item -> not (chosen item)) in
    let front = others s.delayed.front in
    let back = others s.delayed.back in
    { s with delayed = { front; back } }, true
  else s, false

let count_dedicated s change =
  { s with dedicated_running = s.dedicated_running + change }

let shut_down s = { s with shutting_down = true }

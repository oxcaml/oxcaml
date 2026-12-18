(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(** Lean's locks and condition variables: [Std.BaseMutex],
    [Std.BaseRecursiveMutex], [Std.BaseSharedMutex] and [Std.Condvar].

    Lean's runtime uses the locks of the C++ library, which block the calling
    thread and belong to it. Neither property suits the tasks of [Lean_task]. A
    task of the pool may run in a fiber, and may then continue in another domain
    after each wait. A worker blocked in the operating system could not run the
    task that holds the lock, if that task is waiting for its turn in the pool.

    A lock is therefore an atomic field that contains its holders and the queue
    of the requests that wait for it. A request that cannot be granted waits for
    a promise of its own ([Lean_task.get]), so the pool treats it like any other
    waiting task. [unlock] grants the lock to the requests at the head of the
    queue and resolves their promises. The lock is never free while a request is
    queued, and a request never overtakes an earlier one.

    The state of a lock is immutable and is replaced as a whole, so a state that
    has been read is still current if and only if the field still contains it.
    Many tasks may wait for one lock, since a waiting task does not occupy a
    worker. The cost of an operation on a lock, and of sharing a value that
    refers to the lock, must therefore not depend on their number (see [queue]
    and [cell]). *)

(** Identifies the stack on which the calling code runs: the stack of its fiber,
    or of its domain if it does not run in a fiber. A recursive lock belongs to
    a stack, as it belongs to a thread in Lean. A task keeps its stack when it
    continues in another domain. The synchronous tasks that it starts run on its
    stack, as they run on its thread in Lean. A task that [Lean_task] runs on
    the stack of the code that waits for it is not distinguished from that code,
    whereas Lean runs such a task on another thread. *)
external current_stack : unit -> int = "lean_current_stack"
[@@noalloc]

type mode =
  | Exclusive
  | Recursive
  | Shared

type request =
  | Read
  | Write of int
      (** With the stack of the requester, or [no_stack] if the lock is not to
          be granted again to its holder. *)

(** Differs from every result of [current_stack]. *)
let no_stack = -1

let request = function
  | Exclusive -> Write no_stack
  | Recursive -> Write (current_stack ())
  | Shared -> Read

type holders =
  | Free
  | Readers of int
  | Writer of
      { stack : int;
        depth : int  (** How many times the holder has locked the lock. *)
      }

type waiter =
  { request : request;
    granted : unit Lean_task.promise
        (** Resolved once the lock is held on behalf of [request]. *)
  }

(** An immutable queue. Adding an element allocates the same amount of memory
    however long the queue is, and each element is moved from [back] to [front]
    once. *)
type 'a queue =
  { front : 'a list;
        (** The oldest elements, the oldest first. Empty only if the queue is
            empty. *)
    back : 'a list  (** The other elements, the newest first. *)
  }

let empty = { front = []; back = [] }

let add queue element =
  match queue.front with
  | [] -> { front = [element]; back = [] }
  | _ :: _ -> { queue with back = element :: queue.back }

(** The queue without its oldest element. *)
let rest queue =
  match queue.front with
  | [] | [_] -> { front = List.rev queue.back; back = [] }
  | _ :: front -> { queue with front }

type state =
  { holders : holders;
    waiting : waiter queue
        (** If [holders] is [Free], the queue is empty. If it is [Readers], the
            queue is empty or its oldest request is a [Write]. *)
  }

(** The field of a lock or of a condition variable, in a block of its own.

    [Lean_share] visits everything that is reachable from a value before another
    domain receives the value, for example the closure of each task that is
    started. It stops at an object of the runtime that is already marked as
    shared, because such an object synchronises its own accesses and shares the
    values given to it. This block has the mark of a shared reference as its
    first field, so the visit stops here too. Otherwise each task started with a
    closure that refers to a lock would visit all the requests that wait for the
    lock. Nothing in the field needs the visit: the promises are shared from
    their creation, and the rest is not modified.

    The block is only reachable from the lock or the condition variable, which
    neither [Lean_copy] nor [Lean_share_common] enters (see [external_object]).
    No other code therefore takes it for a reference. *)
type 'a cell =
  { mark : Lean_mark.t; [@warning "-unused-field"]
    mutable contents : 'a [@atomic]
  }

let cell contents = { mark = Lean_mark.ref_shared; contents }

type t = { state : state cell }

type condition =
  { sleeping : unit Lean_task.promise queue cell
        (** The promises of the waiting tasks. *)
  }

(** Gives a new object of the runtime the tag of an OxCaml object. Like Lean's
    external objects, a block with that tag is rejected by [Lean_copy] and kept
    unchanged by [Lean_share_common], which would otherwise treat it as a
    constructor and could replace it by a copy or by an equal block. *)
let external_object (block : 'a) : 'a =
  Obj.obj (Obj.with_tag Obj.object_tag (Obj.repr block))

let create () =
  external_object { state = cell { holders = Free; waiting = empty } }

let condition () = external_object { sleeping = cell empty }

(** Waits until the promise is resolved. The promise stays reachable from this
    frame during the wait, so [Lean_task] never treats it as dropped. *)
let wait_for (promise : unit Lean_task.promise) =
  ignore (Lean_task.get (Lean_task.promise_result promise) : unit option);
  ignore (Sys.opaque_identity promise : unit Lean_task.promise)

let wake (promise : unit Lean_task.promise) = Lean_task.resolve promise ()

(** The holders once [request] is granted, if it can be granted immediately. *)
let granted state request =
  match state.holders, request, state.waiting.front with
  | Free, Read, [] -> Some (Readers 1)
  | Free, Write stack, [] -> Some (Writer { stack; depth = 1 })
  | Readers count, Read, [] -> Some (Readers (count + 1))
  | Writer held, Write stack, _ when stack = held.stack && stack <> no_stack ->
    Some (Writer { held with depth = held.depth + 1 })
  | (Free | Readers _ | Writer _), (Read | Write _), _ -> None

(** Grants the lock to the requests at the head of [waiting] that can hold it
    together with [holders]. Returns the new state and the waiters to wake. *)
let rec admit holders waiting woken =
  match holders, waiting.front with
  | Free, ({ request = Read; _ } as waiter) :: _ ->
    admit (Readers 1) (rest waiting) (waiter :: woken)
  | Readers count, ({ request = Read; _ } as waiter) :: _ ->
    admit (Readers (count + 1)) (rest waiting) (waiter :: woken)
  | Free, ({ request = Write stack; _ } as waiter) :: _ ->
    ( { holders = Writer { stack; depth = 1 }; waiting = rest waiting },
      waiter :: woken )
  | (Free | Readers _ | Writer _), _ -> { holders; waiting }, woken

let rec acquire t request waiter =
  let state = Atomic.Loc.get [%atomic.loc t.state.contents] in
  match granted state request with
  | Some holders ->
    if
      not
        (Atomic.Loc.compare_and_set [%atomic.loc t.state.contents] state
           { state with holders })
    then acquire t request waiter
  | None ->
    let waiter =
      match waiter with
      | Some waiter -> waiter
      | None -> { request; granted = Lean_task.new_promise () }
    in
    if
      Atomic.Loc.compare_and_set [%atomic.loc t.state.contents] state
        { state with waiting = add state.waiting waiter }
    then wait_for waiter.granted
    else acquire t request (Some waiter)

(* Code that holds a lock, or waits for one, is recorded in the same way as code
   that holds a reference ([Lean_ref.hold]). While it waits for a task, it
   therefore does not run the callbacks of dropped promises on its stack. Such a
   callback could wait for the same lock, which would then never be released. *)

let lock t mode =
  Lean_ref.hold ();
  acquire t (request mode) None

let rec try_acquire t request =
  let state = Atomic.Loc.get [%atomic.loc t.state.contents] in
  match granted state request with
  | None -> false
  | Some holders ->
    Atomic.Loc.compare_and_set [%atomic.loc t.state.contents] state
      { state with holders }
    || try_acquire t request

let try_lock t mode =
  let acquired = try_acquire t (request mode) in
  if acquired then Lean_ref.hold ();
  acquired

(** Unlocking a lock that is not held is undefined in Lean, and does nothing
    here. *)
let rec unlock t =
  let state = Atomic.Loc.get [%atomic.loc t.state.contents] in
  let holders =
    match state.holders with
    | Free | Readers 1 | Writer { depth = 1; _ } -> Free
    | Readers count -> Readers (count - 1)
    | Writer held -> Writer { held with depth = held.depth - 1 }
  in
  let next, woken = admit holders state.waiting [] in
  if Atomic.Loc.compare_and_set [%atomic.loc t.state.contents] state next
  then (
    List.iter (fun waiter -> wake waiter.granted) (List.rev woken);
    match state.holders with
    | Free -> ()
    | Readers _ | Writer _ -> Lean_ref.release ())
  else unlock t

let rec sleep condition promise =
  let sleeping = Atomic.Loc.get [%atomic.loc condition.sleeping.contents] in
  if
    not
      (Atomic.Loc.compare_and_set [%atomic.loc condition.sleeping.contents]
         sleeping (add sleeping promise))
  then sleep condition promise

(** The promise is queued before the lock is released. A notification sent by
    code that has locked the lock after this point therefore finds it. *)
let wait condition t =
  let promise = Lean_task.new_promise () in
  sleep condition promise;
  unlock t;
  wait_for promise;
  lock t Exclusive

let rec notify_one condition =
  let sleeping = Atomic.Loc.get [%atomic.loc condition.sleeping.contents] in
  match sleeping.front with
  | [] -> ()
  | promise :: _ ->
    if
      Atomic.Loc.compare_and_set [%atomic.loc condition.sleeping.contents]
        sleeping (rest sleeping)
    then wake promise
    else notify_one condition

let notify_all condition =
  let sleeping =
    Atomic.Loc.exchange [%atomic.loc condition.sleeping.contents] empty
  in
  List.iter wake sleeping.front;
  List.iter wake (List.rev sleeping.back)

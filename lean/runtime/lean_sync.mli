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

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Lean's locks and condition variables. A task that waits for a lock or for a
    notification waits as it does for a promise (see [Lean_task]), so its worker
    runs other tasks in the meantime. The requests for a lock are granted in the
    order in which they were made. *)

(** A Lean [Std.BaseMutex], [Std.BaseRecursiveMutex] or [Std.BaseSharedMutex].
    The three differ only in the modes in which they are locked. *)
type t

(** How a lock is requested.

    - [Exclusive]: no other code holds the lock at the same time. A request by
      the code that already holds the lock waits indefinitely.
    - [Recursive]: as [Exclusive], except that the code that holds the lock may
      lock it again. The holder is the task that locked it, together with the
      tasks that run on its stack: the synchronous tasks that it starts, and a
      task that it runs itself because it waited for that task before any worker
      had started it.
    - [Shared]: other code may hold the lock at the same time, also in this
      mode. *)
type mode =
  | Exclusive
  | Recursive
  | Shared

(** Creates a lock that nothing holds. *)
val create : unit -> t

(** Waits until the lock can be held in the given mode, and locks it. *)
val lock : t -> mode -> unit

(** Locks the lock in the given mode if that is possible without waiting.
    Returns whether the lock was locked. *)
val try_lock : t -> mode -> bool

(** Releases the lock once. A lock locked several times in the [Recursive] mode
    is released by as many calls. Any code may release a lock, not only the code
    that locked it. Unlocking a lock that nothing holds does nothing. *)
val unlock : t -> unit

(** A Lean [Std.Condvar]. *)
type condition

(** Creates a condition variable for which no task is waiting. *)
val condition : unit -> condition

(** Releases the lock, which the caller must hold in the [Exclusive] mode, and
    waits for a notification. The lock is locked again before the function
    returns. A notification sent after the lock is released is not missed. *)
val wait : condition -> t -> unit

(** Wakes the task that has waited longest for the condition variable, if any.
*)
val notify_one : condition -> unit

(** Wakes all the tasks waiting for the condition variable. *)
val notify_all : condition -> unit

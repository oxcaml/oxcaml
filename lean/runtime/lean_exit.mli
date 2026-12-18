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

(** Ending the process, as Lean's runtime ends it: internal panics, stack
    overflows, aborts and exits, from any domain. The first domain to end the
    process owns its end: another that tries blocks until it has ended. *)

(** Ends the program for an internal error of the runtime, as Lean's
    [lean_internal_panic] does, from any domain: prints
    [INTERNAL PANIC: message] on the standard error of the process, then aborts
    if [LEAN_ABORT_ON_PANIC] is set, and otherwise exits with status 1. *)
val internal_panic : string -> 'a @@ portable

(** Writes a line to standard error and flushes it. The line and its end are
    one write to the channel. *)
val prerr_line : string -> unit @@ portable

(** Blocks this domain for ever. *)
val sleep_forever : unit -> 'a @@ portable

(** Ends the program as Lean does when the stack of any thread overflows: prints
    [Stack overflow detected. Aborting.] on standard error and aborts. *)
val stack_overflow : unit -> 'a @@ portable

(** Ends the program with SIGABRT, as C's [abort]. *)
val abort : unit -> 'a @@ portable

(** Claims the end of the process for this domain, before it ends the process
    in any way: the first domain to claim it is its only owner. Blocks for
    ever if another domain owns it already, until that domain has ended the
    process; otherwise returns whether this domain owned it already. *)
val claim_exit : unit -> bool @@ portable

(** For [Lean_task.finalize]: whether to wait for the tasks before the process
    ends, which is when nothing has claimed its end. [false] if this domain
    has (it does not wait for the tasks), and blocks for ever if another
    domain has. *)
val wait_for_tasks_at_exit : unit -> bool @@ portable

(** Ends the process with [status] as Lean's C [exit] does, without waiting
    for the tasks, once it has claimed it ([claim_exit]). On the main domain
    it calls [exit], which flushes the channels and runs the functions given
    to [at_exit]. The standard library runs those on the main domain only, so
    on another domain it flushes standard output and standard error and ends
    the process, running no such function. *)
val exit_now : int -> 'a @@ portable

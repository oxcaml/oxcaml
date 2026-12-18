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

(** Ending the process in the same way as Lean's runtime, from any domain:
    internal panics, stack overflows, aborts and exits. The first domain to end
    the process becomes the owner of its end. Any other domain that tries to end
    it blocks until the process has ended. *)

(** Ends the program because of an internal error of the runtime, as Lean's
    [lean_internal_panic] does. May be called from any domain. Prints
    [INTERNAL PANIC: message] on the standard error of the process, then aborts
    if [LEAN_ABORT_ON_PANIC] is set, and otherwise exits with status 1. *)
val internal_panic : string -> 'a @@ portable

(** Flushes the standard output of the process, ignoring any failure. Lean does
    so before each line that it writes with C++'s [std::cerr]: the report of an
    error that [main] returns, and the messages of a panic that ends the
    process. *)
val flush_stdout : unit -> unit @@ portable

(** Writes a line to standard error and flushes it. The line and its newline are
    written to the channel in a single write. *)
val prerr_line : string -> unit @@ portable

(** Blocks this domain indefinitely. *)
val sleep_forever : unit -> 'a @@ portable

(** Ends the program as Lean does when the stack of any thread overflows: prints
    [Stack overflow detected. Aborting.] on standard error and aborts. *)
val stack_overflow : unit -> 'a @@ portable

(** Ends the program with SIGABRT, as C's [abort] does. *)
val abort : unit -> 'a @@ portable

(** Claims the end of the process for this domain, which must be done before it
    ends the process in any way. The first domain to claim it becomes its only
    owner. If another domain already owns it, blocks until that domain has ended
    the process. Otherwise returns whether this domain already owned it. *)
val claim_exit : unit -> bool @@ portable

(** Returns whether to wait for the tasks before the process ends, which is the
    case when no domain has claimed its end. Used by [Lean_task.finalize].
    Returns [false] if this domain has claimed it, as such a domain does not
    wait for the tasks. Blocks indefinitely if another domain has claimed it. *)
val wait_for_tasks_at_exit : unit -> bool @@ portable

(** Claims the end of the process ([claim_exit]), then ends the process with
    [status] as Lean's C [exit] does, without waiting for the tasks. On the main
    domain this calls [exit], which flushes the channels and runs the functions
    registered with [at_exit]. The standard library runs those functions on the
    main domain only, so on any other domain this function only flushes standard
    output and standard error and ends the process. *)
val exit_now : int -> 'a @@ portable

(*= OxCaml-Written-By: ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** Starting, running and terminating a program that calls Lean code, and
    reading its command-line arguments. *)

(** Called by the entry point of a Lean program once the modules of the program
    have been initialised. After this call, Lean code sees that initialisation
    has finished (as reported by Lean's [IO.initializing]) and the task manager
    is started. Tasks can then run in parallel on other domains, instead of on
    the domain that created them, unless the OxCaml runtime cannot create
    domains.

    This function also sets up the process in the same way as Lean:
    - [SIGPIPE] is ignored, so that writing to a closed pipe is an error instead
      of terminating the program.
    - [SIGCHLD] has its default action, so that the program can wait for its
      children even if it was started with that signal ignored.
    - An uncaught [Stack_overflow] aborts the program.
    - An uncaught [Out_of_memory] causes an internal panic.

    Finally, it sets the size of the minor heap to 8M words, unless the program
    has already chosen a size. A size can be chosen with [s=] in [OCAMLRUNPARAM]
    or [CAMLRUNPARAM], with [-ocamlrunparam] at link time or with [Gc.set]. If
    the size chosen at link time or with [Gc.set] is 1M words, which is the
    default of the OxCaml runtime, it cannot be distinguished from the default
    and is replaced. *)
val start : unit -> unit

(** A variant of [start] for an OxCaml program that calls Lean code and keeps
    its own process settings. As with [start], Lean code sees that
    initialisation has finished and the task manager is started. The handling of
    signals, the handler for uncaught exceptions and the minor heap are left
    unchanged. Domains that run tasks use the minor heap size of the domain that
    calls [start_in_host], or the size that the program started with if that is
    larger.

    Until [start_in_host] is called, Lean code that starts a process sets
    [SIGPIPE] to be ignored and [SIGCHLD] to its default action, as [start]
    does. This covers the initialisers of Lean modules, which run before the
    entry point of a Lean program calls [start]. A host whose Lean modules start
    processes during their initialisation therefore finds these two signals
    changed. It can restore its own settings after calling [start_in_host]. *)
val start_in_host : unit -> unit

(** [run main] runs [main], as the entry point of a Lean program does after
    [start]. As in Lean, a stack overflow on the main domain aborts the program
    and [Out_of_memory] causes an internal panic. If [main] raises any other
    exception, the program terminates as an OxCaml program does on an uncaught
    exception, except that, as in Lean, it does not wait for the tasks to
    finish. *)
val run : (unit -> unit) -> unit

(** Terminates the program as Lean does when [main] returns an error with text
    [message]. Waits for the tasks to finish, flushes standard output, prints
    [uncaught exception: message] on standard error, if possible, and exits with
    status 1. *)
val uncaught_error : string -> 'a

(** Returns the arguments of the program, excluding the program name, in the
    form in which Lean's [main] receives them. Each invalid sequence of bytes is
    replaced by U+FFFD, as in Lean's [lean_mk_string], so the arguments are
    valid UTF-8. *)
val arguments : unit -> string list

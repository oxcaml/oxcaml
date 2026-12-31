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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* Internal panics. Lean's [lean_internal_panic] prints its message on the
   standard error that the process started with, even if Lean code has replaced
   it. It then aborts if the environment variable [LEAN_ABORT_ON_PANIC] is set,
   to any value, and otherwise calls C's [exit] with status 1, on whichever
   thread it is running. Nothing can catch it. *)

external sys_exit : int -> 'a @@ portable = "caml_sys_exit"

let best_effort f = try f () with Sys_error _ | Sys_blocked_io -> ()

let rec sleep_forever () =
  (try Unix.sleep 1 with Unix.Unix_error _ -> ());
  sleep_forever ()

(* Standard output is buffered as C's [stdout] is (see [Lean_stream]). Apart
   from the program's own flushes, Lean's runtime flushes it in two places: C's
   [exit], and each write to C++'s [std::cerr], to which [std::cout] is tied.
   Lean writes with [std::cerr] the report of an error that [main] returns and
   the messages of a panic that ends the process. A failure to flush is
   ignored. *)
let flush channel = best_effort (fun () -> Out_channel.flush channel)

let flush_stdout () = flush Out_channel.stdout

(* Like C's [abort], except that SIGABRT is sent to the process, and so may be
   delivered to another thread. This thread waits for it. A handler installed by
   the program is not run. As with C's [abort], the output that standard output
   has buffered is lost. *)
let[@inline never] abort () =
  (try
     Sys.Safe.set_signal Sys.sigabrt Signal_default;
     ignore (Unix.sigprocmask SIG_UNBLOCK [Sys.sigabrt] : int list)
   with Invalid_argument _ | Sys_error _ | Unix.Unix_error _ -> ());
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  sleep_forever ()

(* The end of the process has a single owner: the first domain to decide to end
   it, whether by [IO.Process.exit], an internal panic, an exception that
   escapes [main] or the return of [main]. [owner] is the number of that domain,
   or -1 while there is no owner. Only the owner continues. A domain that finds
   another owner blocks until the process has ended, so that two domains never
   end the process at the same time, and the exit status is that of the
   owner. *)
let owner = Atomic.make (-1)

(* Whether this domain already owned the end of the process. *)
let claim_exit () =
  let self = (Domain.self () :> int) in
  if Atomic.compare_and_set owner (-1) self
  then false
  else if Atomic.get owner = self
  then true
  else sleep_forever ()

let wait_for_tasks_at_exit () =
  let owner = Atomic.get owner in
  if owner = -1
  then true
  else if owner = (Domain.self () :> int)
  then false
  else sleep_forever ()

(* C's [exit] discards output that it cannot write, such as output to a full
   non-blocking pipe, where [flush_all], registered with [at_exit], would raise
   [Sys_blocked_io]. Closing the channel discards its buffer. *)
let flush_or_drop channel =
  try Out_channel.flush channel with
  | Sys_blocked_io -> close_out_noerr channel
  | Sys_error _ -> ()

(* The number of bytes that the channel of the standard input of the process has
   read from the descriptor and that Lean code has not consumed. [Lean_stream]
   records the number after each read, so that the end of the process does not
   need the channel, which a task blocked in a read keeps locked. *)
let stdin_read_ahead = Atomic.make 0

let buffered_stdin count = Atomic.set stdin_read_ahead count

(* C's [exit] moves the position of a standard input that can seek back to the
   first byte that the program has not consumed. The channel has read further
   than that. The process that reads the file next, such as the next command of
   a shell script, then continues from that byte. As in C, the position is moved
   back from where it is, by the number of bytes read ahead. A child that
   inherited standard input may have moved it since the channel last read. This
   is done once, although several of the functions that end the process call
   this function. *)
let unread_stdin () =
  match Atomic.exchange stdin_read_ahead 0 with
  | 0 -> ()
  | count -> (
    try ignore (Unix.lseek Unix.stdin (-count) SEEK_CUR : int)
    with Unix.Unix_error _ -> ())

(* Runs after [Lean_task.finalize], which was registered with
   [Domain.Safe.at_exit] later and so runs first. The end of a process whose
   tasks have finished is claimed like any other. *)
let () =
  Domain.Safe.at_exit (fun () ->
      ignore (claim_exit () : bool);
      unread_stdin ();
      flush_or_drop Out_channel.stdout;
      flush_or_drop Out_channel.stderr)

(* [exit] flushes the channels, as C's [exit] flushes [stdio], and runs the
   functions registered with [at_exit]. It raises only the exceptions that those
   functions raise. The standard library runs those functions on the main domain
   only, so [exit_on_main_domain] is only called there. *)
let exit_on_main_domain : int -> 'a = Obj.magic_portable Stdlib.exit

(* Ends the process on any domain without running the functions registered with
   [at_exit], which include those of a host program. The standard streams are
   dealt with as C's [exit] does. A flush waits only for a write to the same
   channel that another thread has started: it does not take the lock of the
   writes of Lean code (see [Lean_stream]). Lean code buffers no other
   output. *)
let stop_now status =
  ignore (claim_exit () : bool);
  unread_stdin ();
  flush Out_channel.stdout;
  flush Out_channel.stderr;
  sys_exit status

let exit_now status =
  (* If this domain is already the owner, it is running the functions registered
     with [at_exit], one of which ends the process. Those functions belong to
     the program and to the host, and may raise any exception. The process ends
     in either case. *)
  (if (not (claim_exit ())) && Domain.is_main_domain ()
   then try exit_on_main_domain status with _ -> ());
  stop_now status

(* The whole line is written in a single write, so that a domain that ends the
   process concurrently, and flushes, cannot leave the line without its
   newline. *)
let prerr_line line =
  Out_channel.output_string Out_channel.stderr (line ^ "\n");
  Out_channel.flush Out_channel.stderr

(* Lean's message for a stack overflow, after which it aborts. *)
let[@inline never] stack_overflow () =
  best_effort (fun () ->
      Out_channel.output_string Out_channel.stderr
        "\nStack overflow detected. Aborting.\n";
      Out_channel.flush Out_channel.stderr);
  abort ()

(* Lean writes the message with C's [fprintf], which does not flush standard
   output. The output that standard output has buffered therefore follows the
   message when the process exits, and is lost when it aborts. *)
let[@inline never] panic ~exit message =
  best_effort (fun () -> prerr_line ("INTERNAL PANIC: " ^ message));
  if Option.is_some (Sys.getenv_opt "LEAN_ABORT_ON_PANIC") then abort ();
  exit 1

let[@inline never] internal_panic message = panic ~exit:exit_now message

let uncaught_error message =
  flush_stdout ();
  best_effort (fun () -> prerr_line ("uncaught exception: " ^ message));
  exit_now 1

(* The Lean code that called the function is abandoned part of the way through:
   a reference can be taken, and a lock of Lean code locked. Code of the host
   that used such a value would wait for it indefinitely, so this function
   calls none. The default printer is used, and not a printer that the host
   registered. The process ends without the functions registered with
   [at_exit], on the main domain too ([stop_now]). Asynchronous code of the
   host, such as a signal handler, can still run before the process ends. *)
let[@inline never] uncaught_exception
    ?(where = "an OxCaml function called by Lean code") exn =
  match exn with
  | Out_of_memory -> panic ~exit:stop_now "out of memory"
  | _ ->
    let backtrace =
      match Printexc.get_backtrace () with
      | "" -> ""
      | backtrace -> "\n" ^ backtrace
    in
    flush_stdout ();
    best_effort (fun () ->
        prerr_line
          (Printf.sprintf "Lean runtime: %s raised %s%s" where
             (Printexc.to_string_default exn)
             backtrace));
    stop_now 2

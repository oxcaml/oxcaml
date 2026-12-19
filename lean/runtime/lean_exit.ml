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

(* Internal panics. Lean's [lean_internal_panic] prints its message on the
   standard error that the process started with, whatever Lean code has put in
   its place, then aborts if the environment variable [LEAN_ABORT_ON_PANIC] is
   set, with any value, and otherwise calls C's [exit] with status 1, on
   whatever thread it is. Nothing can catch it. *)

external sys_exit : int -> 'a @@ portable = "caml_sys_exit"

let rec sleep_forever () =
  (try Unix.sleep 1 with Unix.Unix_error _ -> ());
  sleep_forever ()

(* What Lean code writes on standard output is written before a panic, as in
   Lean, even one that aborts. *)
let flush_stdout () = try Out_channel.flush Out_channel.stdout with _ -> ()

(* As C's [abort], but SIGABRT goes to the process, and so to a thread that
   need not be this one, which waits for it. A handler that the program set is
   not run. *)
let[@inline never] abort () =
  flush_stdout ();
  (try
     Sys.Safe.set_signal Sys.sigabrt Signal_default;
     ignore (Unix.sigprocmask SIG_UNBLOCK [Sys.sigabrt] : int list)
   with _ -> ());
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  sleep_forever ()

(* The end of the process has one owner, the first domain to decide to end
   it, whether by [IO.Process.exit], an internal panic, an exception that
   escapes [main] or [main] returning: [owner] is its number, or -1 while
   there is none. Only the owner goes on. A domain that finds another owner
   blocks until the process has ended, so that two domains never end it at
   once and the status is the owner's. *)
let owner = Atomic.make (-1)

(* Whether this domain owned the end of the process already. *)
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

(* C's [exit] drops what it cannot write, as to a full pipe that does not
   block, where [flush_all], given to [at_exit], would raise
   [Sys_blocked_io]: closing the channel drops its buffer. *)
let flush_or_drop channel =
  try Out_channel.flush channel with
  | Sys_blocked_io -> close_out_noerr channel
  | _ -> ()

(* After [Lean_task.finalize], which was given to [Domain.Safe.at_exit]
   later, and so runs first: the end of a process whose tasks have finished
   is claimed like any other. *)
let () =
  Domain.Safe.at_exit (fun () ->
      ignore (claim_exit () : bool);
      flush_or_drop Out_channel.stdout;
      flush_or_drop Out_channel.stderr)

(* [exit] flushes the channels, as C's [exit] flushes [stdio], and runs the
   functions given to [at_exit]. It raises only what they raise. The standard
   library runs those functions on the main domain only, so it is only called
   there. *)
let exit_on_main_domain : int -> 'a = Obj.magic_portable Stdlib.exit

let flush_standard_channels () =
  flush_stdout ();
  try Out_channel.flush Out_channel.stderr with _ -> ()

let exit_now status =
  (* Already the owner, this domain is running the functions given to
     [at_exit], one of which ends the process. *)
  if (not (claim_exit ())) && Domain.is_main_domain ()
  then (try exit_on_main_domain status with _ -> ());
  flush_standard_channels ();
  sys_exit status

(* One write of the whole line, so that a domain that ends the process
   meanwhile, and flushes, cannot leave the line without its end. *)
let prerr_line line =
  prerr_string (line ^ "\n");
  flush stderr

(* Lean's message for a stack that overflows, after which it aborts. *)
let[@inline never] stack_overflow () =
  (try
     prerr_string "\nStack overflow detected. Aborting.\n";
     flush stderr
   with _ -> ());
  abort ()

let[@inline never] internal_panic message =
  flush_stdout ();
  (try prerr_line ("INTERNAL PANIC: " ^ message) with _ -> ());
  if Option.is_some (Sys.getenv_opt "LEAN_ABORT_ON_PANIC") then abort ();
  exit_now 1

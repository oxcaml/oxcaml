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

(*= OxCaml-Written-By: ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* Panics, [sorry] and the output of Lean's debugging functions. *)

open Lean_io

external supports_backtrace : unit -> bool = "lean_supports_backtrace"
[@@noalloc]

(* Lean writes the output of a panic to its own standard error, which a program
   can replace, unless the panic is about to end the process. In that case Lean
   writes to the standard error of the process with C++'s [std::cerr], which
   first flushes standard output. As in Lean, a line that cannot be written is
   lost and the panic continues. A Lean stream returns its errors in its result.
   A write to the standard error of the process raises [Sys_error], or
   [Sys_blocked_io] if the descriptor is non-blocking and full. *)
let panic_eprintln ~direct line =
  Lean_exit.best_effort (fun () ->
      if direct
      then (
        Lean_exit.flush_stdout ();
        Lean_exit.prerr_line line)
      else
        let (_ : unit io) = (lean_get_stderr ()).put_str (line ^ "\n") () in
        ())

(* The frames are OxCaml frames, which have names and positions only in code
   compiled with [-g]. *)
let[@inline never] print_backtrace ~direct =
  if not (supports_backtrace ())
  then panic_eprintln ~direct "(stack trace unavailable)"
  else
    let frames =
      match Printexc.backtrace_slots (Printexc.get_callstack 100) with
      | None -> []
      | Some slots ->
        List.filter_map (Printexc.Slot.format 1) (Array.to_list slots)
    in
    match frames with
    | [] -> panic_eprintln ~direct "(stack trace unavailable)"
    | _ :: _ -> List.iter (panic_eprintln ~direct) frames

(* Prints the message of a panic, followed by a backtrace unless
   [LEAN_BACKTRACE] is [0]. *)
let report_panic ~direct msg =
  panic_eprintln ~direct msg;
  if supports_backtrace ()
  then
    match Sys.getenv_opt "LEAN_BACKTRACE" with
    | Some "0" -> ()
    | Some _ | None ->
      panic_eprintln ~direct "backtrace:";
      print_backtrace ~direct

let abort_on_panic () = Option.is_some (Sys.getenv_opt "LEAN_ABORT_ON_PANIC")

let lean_panic_fn default (msg : string) =
  let direct = abort_on_panic () in
  report_panic ~direct msg;
  if direct then Lean_exit.abort ();
  default

let lean_panic_fn_borrowed = lean_panic_fn

(* [Promise.result!] of a promise dropped without being resolved. Lean prints
   the panic on the standard error of the process, then either aborts or blocks
   the thread indefinitely. *)
let lean_option_get_or_block (value : Lean_value.t option) =
  match value with
  | Some value -> value
  | None ->
    report_panic ~direct:true
      "PANIC: Promise.result!: promise has been dropped without ever being \
       resolved";
    if abort_on_panic () then Lean_exit.abort ();
    Lean_exit.sleep_forever ()

let lean_sorry (_ : Lean_prim.lean_bool) =
  Lean_exit.internal_panic "executed 'sorry'"

let lean_dbg_trace (s : string) (f : unit -> 'a) =
  panic_eprintln ~direct:false s;
  f ()

let lean_dbg_trace_if_shared (_ : string) (a : 'a) = a

(* As in Lean, the trace is written like the message of a panic: to the standard
   error of the process if [LEAN_ABORT_ON_PANIC] is set, and otherwise to Lean's
   standard error. *)
let lean_dbg_stack_trace (f : unit -> 'a) =
  print_backtrace ~direct:(abort_on_panic ());
  f ()

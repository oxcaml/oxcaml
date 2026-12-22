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

(* The start-up and the end of a program that calls Lean code. *)

(* Lean code recurses deeply and each minor collection scans the whole stack, so
   reducing the number of minor collections helps. *)
let minor_heap_words = 8 * 1024 * 1024

(* [Minor_heap_def] in the OxCaml runtime ([runtime/caml/config.h]). A size set
   at link time can only be detected by comparison with this value. *)
let default_minor_heap_words = 1024 * 1024

let minor_heap_size_set () =
  (Gc.get ()).minor_heap_size <> default_minor_heap_words
  || List.exists
       (fun var ->
         match Sys.getenv_opt var with
         | None -> false
         | Some params ->
           List.exists
             (String.starts_with ~prefix:"s=")
             (String.split_on_char ',' params))
       ["OCAMLRUNPARAM"; "CAMLRUNPARAM"]

(* Lean aborts a program whose stack overflows, with the message printed by
   [Lean_exit.stack_overflow]. It terminates a program that runs out of memory
   with an internal panic. *)
let report_uncaught exn backtrace =
  match exn with
  | Stack_overflow -> Lean_exit.stack_overflow ()
  | Out_of_memory -> Lean_exit.internal_panic "out of memory"
  | _ -> Printexc.default_uncaught_exception_handler exn backtrace

let start_tasks () =
  Lean_io.lean_io_mark_end_initialization ();
  Lean_tasks.lean_init_task_manager ()

let start_in_host () =
  Lean_io.keep_signals ();
  start_tasks ()

let start () =
  Printexc.Safe.set_uncaught_exception_handler report_uncaught;
  Sys.Safe.set_signal Sys.sigpipe Signal_ignore;
  Sys.Safe.set_signal Sys.sigchld Signal_default;
  if not (minor_heap_size_set ())
  then Gc.set { (Gc.get ()) with minor_heap_size = minor_heap_words };
  start_tasks ()

(* Before reporting an uncaught exception, [Printexc] runs the functions
   registered with [at_exit]. These include [Lean_task.finalize], which waits
   for the tasks. In Lean, a [main] that fails does not wait for the tasks. A
   stack overflow is an asynchronous exception, which can only be caught with
   [Sys.with_async_exns].

   [Sys.with_async_exns] raises an exception of [main] again from its own frame,
   which replaces the backtrace of the exception. The backtrace is therefore
   recorded before the exception leaves [main], so that the report of an
   uncaught exception lists the Lean declarations that led to it. *)
let run main =
  let raised_from = ref None in
  let main () =
    try main ()
    with exn ->
      raised_from := Some (Printexc.get_raw_backtrace ());
      raise exn
  in
  match Sys.with_async_exns main with
  | () -> ()
  | exception Stack_overflow -> Lean_exit.stack_overflow ()
  | exception Out_of_memory -> Lean_exit.internal_panic "out of memory"
  | exception exn ->
    let backtrace =
      match !raised_from with
      | Some backtrace -> backtrace
      | None -> Printexc.get_raw_backtrace ()
    in
    ignore (Lean_exit.claim_exit () : bool);
    Printexc.raise_with_backtrace exn backtrace

(* The [main] function generated by Lean waits for the tasks before it reports
   the error. A task that ends the process during that wait does so before the
   error is reported. *)
let uncaught_error message =
  Lean_tasks.lean_finalize_task_manager ();
  Lean_exit.uncaught_error message

let arguments () =
  match Array.to_list Sys.argv with
  | [] -> []
  | _program :: arguments -> List.map Lean_io.make_valid_utf_8 arguments

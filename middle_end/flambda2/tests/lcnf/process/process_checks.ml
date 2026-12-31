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

(* Checks of the Lean runtime that need a process of their own. Each check runs
   programs compiled from Lean code (see dune) in a particular environment: with
   a standard stream that is closed, full, non-blocking or a terminal, under a
   limit on open descriptors, or inside an OxCaml program. It then examines how
   each program ended and what it printed. Two of the checks measure a cost and
   fail if it exceeds a bound.

   Usage: process_checks checks LEAN_TEST TIMEOUT

   The program runs every check and prints PASS, SKIP or FAIL with the name of
   each. A check that cannot run on this machine, or that has a case that
   cannot, is reported as SKIP with the reason. The program exits with status 0
   if no check fails, and 1 otherwise. LEAN_TEST is the program lean_test (see
   ../tools/lean_test.ml), with which each command of a check runs, for at most
   TIMEOUT seconds.

   A check also runs this program, with other arguments, as a command that
   prepares the standard streams of a program (see the end of the file). *)

exception Failed of string

let fail fmt = Printf.ksprintf (fun message -> raise (Failed message)) fmt

(* The reasons for which the running check has not run some of its cases. *)
let skipped = ref []

let skip reason = skipped := reason :: !skipped

let lean_test = ref ""

let timeout = ref ""

(* How a command ended, as lean_test describes it ("exit 0", "signal 11",
   "timeout"), and what it wrote to its standard output and error. *)
type outcome =
  { ending : string;
    stdout : string;
    stderr : string
  }

let read file = In_channel.with_open_bin file In_channel.input_all

(* Runs a command under the time limit. The first word of the command is the
   path of a program. The standard input of the command is empty. The command
   inherits no descriptor other than its standard streams, as the checks of the
   limit on descriptors require. *)
let run command =
  let arguments =
    !lean_test :: "run" :: "-timeout" :: !timeout :: "-o" :: "run" :: command
  in
  let pid =
    Unix.create_process !lean_test (Array.of_list arguments) Unix.stdin
      Unix.stdout Unix.stderr
  in
  (match Unix.waitpid [] pid with
  | _, Unix.WEXITED 0 -> ()
  | _, (Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _) ->
    fail "lean_test failed");
  { ending = String.trim (read "run.status");
    stdout = read "run.stdout";
    stderr = read "run.stderr"
  }

let describe outcome =
  Printf.sprintf "%s, standard output %S, standard error %S" outcome.ending
    outcome.stdout outcome.stderr

(* Fails unless the command of [outcome], which [what] describes, exited with
   status 0 after writing exactly [stdout] to its standard output and [stderr]
   to its standard error. *)
let expect ?(stdout = "") ?(stderr = "") what outcome =
  if
    not
      (String.equal outcome.ending "exit 0"
      && String.equal outcome.stdout stdout
      && String.equal outcome.stderr stderr)
  then
    fail "%s: %s; expected exit 0, standard output %S, standard error %S" what
      (describe outcome) stdout stderr

(* The natural number that the command of [outcome] printed, if it exited with
   status 0 and printed nothing else. *)
let printed_number outcome =
  match
    outcome.ending, String.split_on_char '\n' outcome.stdout, outcome.stderr
  with
  | "exit 0", [digits; ""], ""
    when (not (String.equal digits ""))
         && String.for_all (fun c -> '0' <= c && c <= '9') digits ->
    int_of_string_opt digits
  | _ -> None

let shell script arguments = "/bin/sh" :: "-c" :: script :: "sh" :: arguments

(* A command that runs [command] with at most [limit] open descriptors. A shell
   sets the limit, since the unix library cannot. *)
let with_descriptors limit command =
  shell (Printf.sprintf "ulimit -n %d && exec \"$@\"" limit) command

(* A command that runs [command] with a single worker for the tasks of the Lean
   runtime. *)
let with_one_worker command = "/usr/bin/env" :: "LEAN_NUM_THREADS=1" :: command

(* A command that runs this program with other arguments. *)
let self arguments = Sys.executable_name :: arguments

(* A standard stream that is closed when a program starts is connected to the
   null device, as in Lean. Otherwise a pipe to a child created later would
   reuse its descriptor, and the child would receive that pipe as the stream.
   The program prints 42, the status of a child whose standard input is the null
   device. *)
let closed_standard_streams () =
  expect "closed_streams.exe with standard input closed" ~stdout:"42\n"
    (run (shell "exec ./closed_streams.exe <&-" []))

(* A program that starts many children in succession, as Lean programs do, does
   not run out of descriptors. Lean closes the pipes of a child as soon as the
   program drops them, whereas the OxCaml runtime closes them when descriptors
   run out. Under a limit of 64 descriptors, the 28th child used to fail. *)
let descriptors_of_dropped_children () =
  expect "many_children.exe with at most 64 descriptors" ~stdout:"done\n"
    (run (with_one_worker (with_descriptors 64 ["./many_children.exe"])))

(* Handles and pipes dropped by the main thread are closed when a task runs out
   of descriptors while the main thread is sleeping. Previously, a collection on
   the domain of the task could not run the finalisers of objects created by the
   main domain, and the task failed with EMFILE under a limit of 64 descriptors.
   Across drops file handles, and Handover drops the pipes of children. In
   Raceopen, tasks that run out of descriptors simultaneously each run a
   collection and retry. One task used to retry while another was still closing
   the descriptors that both had found, and failed. *)
let descriptors_across_domains () =
  List.iter
    (fun (program, wanted) ->
      expect
        (program ^ " with at most 64 descriptors")
        ~stdout:wanted
        (run (with_one_worker (with_descriptors 64 ["./" ^ program]))))
    [ "across.exe", "child: 0\n";
      "handover.exe", "done\n";
      "raceopen.exe", "failed: 0\n" ]

(* Starting a child first flushes standard output, so that the output of the
   child comes after it. As in Lean, a failed flush does not prevent the child
   from starting. With standard output on /dev/full, the Sys_error raised by the
   flush used to end the program with status 2. On a full non-blocking pipe,
   Sys_blocked_io used to end it. (The program ends with forceExit, which does
   not flush. The fate of output still buffered at exit is a separate
   matter.) *)
let spawn_after_failed_flush () =
  let case where command =
    expect
      ("full_stdout.exe with standard output on a full " ^ where)
      ~stderr:"child: 0\n" (run command)
  in
  (match Unix.access "/dev/full" [Unix.W_OK] with
  | () -> case "device" (shell "exec ./full_stdout.exe > /dev/full" [])
  | exception Unix.Unix_error _ ->
    skip "the case of a device, since /dev/full cannot be written to");
  case "pipe" (self ["full-stdout"; "./full_stdout.exe"])

(* The limit on open descriptors, or [None] if there is none. A shell reports
   it, since the unix library cannot. *)
let descriptor_limit () =
  let output = Unix.open_process_in "ulimit -n" in
  let limit = In_channel.input_line output in
  ignore (Unix.close_process_in output : Unix.process_status);
  Option.bind limit int_of_string_opt

(* The cost of polling a child with tryWait while its standard input is open
   does not grow with the number of handles that the program has open. With
   4,096 open handles, 1,000 polls used to allocate 24.6 million words, because
   each poll traversed the list of open handles and rebuilt it. The check bounds
   the number of words allocated (which Lean's heartbeats count here) at 100 per
   poll. *)
let polling_cost () =
  let handles =
    match descriptor_limit () with
    | None -> 4096
    | Some limit -> if limit > 4196 then 4096 else limit - 100
  in
  let outcome = run ["./pollscale.exe"; string_of_int handles] in
  match printed_number outcome with
  | Some words when words <= 100_000 -> ()
  | Some _ | None ->
    fail
      "pollscale.exe %d: %s; expected exit 0 and at most 100000 words \
       allocated by 1000 polls"
      handles (describe outcome)

(* A final line without a newline is returned at the end of the input, from a
   pipe or from a terminal, as in Lean. On a terminal, more input can follow the
   end of the input (Ctrl-D twice). There, getLine used to read again after the
   end of the input, so it waited and joined the text to the next line. The
   terminal is created by this program (see [on_terminal]). *)
let last_line_without_newline () =
  let case where command =
    expect
      ("last_line.exe reading abc and the end from a " ^ where)
      ~stdout:"\"abc\"\n" (run command)
  in
  case "pipe" (shell "printf abc | ./last_line.exe" []);
  case "terminal" (self ["on-terminal"; "./last_line.exe"])

(* The cost of opening a handle does not depend on the number of handles that
   the program keeps open. With 16,000 open, each open used to traverse all of
   them, and the program took 2.1s instead of 0.16s. The time for 16,000 opens,
   taking the best of three runs, must be at most 64 times that for 1,000. (A
   constant cost per open would give 16 times.) The check is skipped if the
   limit on descriptors is too low for 16,000. *)
let opening_cost () =
  if Sys.command "ulimit -n 16200 2> /dev/null" <> 0
  then skip "the limit on open descriptors cannot be raised to 16200"
  else
    let time count =
      let outcome =
        run (with_descriptors 16200 ["./opens.exe"; string_of_int count])
      in
      match printed_number outcome with
      | Some milliseconds -> milliseconds
      | None ->
        fail "opens.exe %d: %s; expected exit 0 and a number of milliseconds"
          count (describe outcome)
    in
    let best count =
      List.fold_left
        (fun best () -> Int.min best (time count))
        max_int [(); (); ()]
    in
    let few = best 1000 in
    let many = best 16000 in
    if many > 64 * Int.max few 4
    then
      fail
        "opening 16000 handles took %dms, and 1000 %dms; expected at most 64 \
         times as long"
        many few

(* The number of the error EAGAIN, which depends on the system (see
   process_checks_stubs.c). *)
external eagain : unit -> int = "process_checks_eagain"

(* Reading from a non-blocking standard input with nothing yet to read fails
   with EAGAIN, as in Lean. The read used to raise Sys_blocked_io, which escaped
   from the program. A read that has obtained some bytes when the next read
   would block returns them, as in Lean. They used to be lost, and the read
   failed. A getLine that has read part of a line fails, as in Lean, and leaves
   the partial line for the next read. It used to return the partial line. (In
   Lean, every later getLine fails too.)

   The writer and the program take turns through two FIFOs (see
   [write_in_turns]). *)
let nonblocking_standard_input () =
  let eagain =
    Printf.sprintf
      "caught: resource exhausted (error code: %d, resource temporarily \
       unavailable)\n"
      (eagain ())
  in
  List.iter
    (fun (mode, wanted) ->
      List.iter
        (fun fifo ->
          if Sys.file_exists fifo then Sys.remove fifo;
          Unix.mkfifo fifo 0o600)
        ["nonblocking.go"; "nonblocking.ack"];
      expect
        ("nonblocking.exe " ^ mode)
        ~stdout:wanted
        (run (self ["turns"; mode])))
    [ "empty", eagain;
      "partial", "[49, 50, 51]\n[52, 53, 54, 55, 10]\n";
      "line", eagain ^ "\"1234567\\n\"\n" ]

(* A host that starts the runtime with Lean_program.start_in_host keeps its own
   handling of SIGPIPE when Lean code starts a child. SIGPIPE used to be set to
   be ignored each time a child was started. *)
let host_sigpipe () =
  expect "host_child.exe" ~stdout:"default\n" (run ["./host_child.exe"])

(* Handles sent through promises that have been resolved and dropped are closed
   when descriptors run out. The promises that have not yet been dropped do not
   keep the values of the others alive. Under a limit of 64 descriptors, the
   program used to fail with EMFILE. *)
let handles_sent_through_promises () =
  expect "handle_batch.exe with at most 64 descriptors" ~stdout:"done\n"
    (run (with_one_worker (with_descriptors 64 ["./handle_batch.exe"])))

(* At the end of the program, the dropped promises are found before the queued
   tasks are run on the main domain, where they may block. Here the blocking
   task is a second reader of standard input, and the writer waits until the
   callback of a dropped promise reports that the program is ready (see
   [feed_when_ready]). This used to hang. *)
let queued_reader_at_the_end () =
  expect "queue_read.exe" ~stdout:"ready\nreceived one\nreceived two\n"
    (run (with_one_worker (self ["feed-when-ready"])))

let checks =
  [ "closed_standard_streams", closed_standard_streams;
    "descriptors_of_dropped_children", descriptors_of_dropped_children;
    "descriptors_across_domains", descriptors_across_domains;
    "spawn_after_failed_flush", spawn_after_failed_flush;
    "polling_cost", polling_cost;
    "last_line_without_newline", last_line_without_newline;
    "opening_cost", opening_cost;
    "nonblocking_standard_input", nonblocking_standard_input;
    "host_sigpipe", host_sigpipe;
    "handles_sent_through_promises", handles_sent_through_promises;
    "queued_reader_at_the_end", queued_reader_at_the_end ]

let run_checks () =
  let failed =
    List.fold_left
      (fun failed (name, check) ->
        skipped := [];
        match check () with
        | () ->
          (match List.rev !skipped with
          | [] -> Printf.printf "PASS %s\n%!" name
          | reasons ->
            Printf.printf "SKIP %s: %s\n%!" name (String.concat "; " reasons));
          failed
        | exception Failed message ->
          Printf.printf "FAIL %s: %s\n%!" name message;
          true
        | exception exn ->
          Printf.printf "FAIL %s: exception %s\n%!" name
            (Printexc.to_string exn);
          true)
      false checks
  in
  exit (if failed then 1 else 0)

(* The rest of the file is what this program does when a check runs it as a
   command. *)

let exec command = Unix.execvp (List.hd command) (Array.of_list command)

(* Runs a command with a full non-blocking pipe as its standard output. The
   standard input of the command is the reading end of the pipe, so that the
   pipe has a reader. *)
let with_full_stdout command =
  let read_end, write_end = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock write_end;
  let block = Bytes.make 4096 'x' in
  (try
     while true do
       ignore (Unix.single_write write_end block 0 4096 : int)
     done
   with Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) -> ());
  Unix.dup2 read_end Unix.stdin;
  Unix.dup2 write_end Unix.stdout;
  exec command

(* Waits for the process [pid] and returns its exit status, or 255 if a signal
   ended it. *)
let wait_for pid =
  match Unix.waitpid [] pid with
  | _, Unix.WEXITED status -> status
  | _, (Unix.WSIGNALED _ | Unix.WSTOPPED _) ->
    prerr_endline "a signal ended the program";
    255

(* A new pseudo-terminal: the side of the program that controls it, and the
   terminal (see process_checks_stubs.c). *)
external open_terminal : unit -> Unix.file_descr * Unix.file_descr
  = "process_checks_open_terminal"

(* Runs a program with a terminal as its standard input. The terminal receives a
   line without a newline and then the end of the input twice (Ctrl-D), and more
   input a second later. A getLine that waits for more after the end of the
   input gets the latter. *)
let on_terminal program =
  let controller, terminal = open_terminal () in
  let pid =
    Unix.create_process program [| program |] terminal Unix.stdout Unix.stderr
  in
  let write text =
    ignore (Unix.write_substring controller text 0 (String.length text) : int)
  in
  write "abc\004\004";
  Unix.sleepf 1.;
  write "def\n";
  let status = wait_for pid in
  (* The terminal stays open until here: input that a terminal has not delivered
     can be lost when its last descriptor is closed. *)
  Unix.close terminal;
  Unix.close controller;
  exit status

(* Runs nonblocking.exe with a non-blocking pipe as its standard input, and
   writes to the pipe in turn with the program. In each turn, the writer writes
   a line to the FIFO nonblocking.go when it has written a part of the input,
   then waits for a line on the FIFO nonblocking.ack, which the program writes
   when it has read that part. In the mode empty, the writer writes nothing.
   Otherwise it writes a line in two parts. *)
let write_in_turns mode =
  let read_end, write_end = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock read_end;
  let program =
    Unix.create_process "./nonblocking.exe"
      [| "./nonblocking.exe"; mode |]
      read_end Unix.stdout Unix.stderr
  in
  Unix.close read_end;
  (* A program that ends early closes the pipe and the FIFOs. The signal is
     ignored only once the program has started, since a program inherits the
     signals that are ignored. *)
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  (try
     Out_channel.with_open_text "nonblocking.go" (fun go ->
         In_channel.with_open_text "nonblocking.ack" (fun ack ->
             let write text =
               ignore
                 (Unix.write_substring write_end text 0 (String.length text)
                   : int)
             in
             let turn () =
               output_string go "go\n";
               flush go;
               ignore (input_line ack : string)
             in
             if String.equal mode "empty"
             then turn ()
             else (
               write "123";
               turn ();
               write "4567\n";
               turn ())))
   with Sys_error _ | End_of_file | Unix.Unix_error _ -> ());
  Unix.close write_end;
  exit (wait_for program)

(* Runs queue_read.exe with a pipe as its standard input, and writes two lines
   to the pipe once the program has printed "ready", or after ten seconds. The
   program must print "ready" when the callback of its dropped promise runs,
   before it reads the lines. This command then prints the lines that the
   program printed, sorted, since the two readers finish in either order. *)
let feed_when_ready () =
  let printed = "queue_read.lines" in
  let read_end, write_end = Unix.pipe ~cloexec:true () in
  let output =
    Unix.openfile printed
      [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC; Unix.O_CLOEXEC]
      0o600
  in
  let program =
    Unix.create_process "./queue_read.exe" [| "./queue_read.exe" |] read_end
      output Unix.stderr
  in
  Unix.close read_end;
  Unix.close output;
  let lines () = String.split_on_char '\n' (read printed) in
  let ready () = List.mem "ready" (lines ()) in
  let rec wait tries =
    if tries > 0 && not (ready ())
    then (
      Unix.sleepf 0.05;
      wait (tries - 1))
  in
  wait 200;
  if not (ready ()) then print_endline "not ready before its input";
  let input = "one\ntwo\n" in
  ignore (Unix.write_substring write_end input 0 (String.length input) : int);
  Unix.close write_end;
  let status = wait_for program in
  List.iter
    (fun line -> if not (String.equal line "") then print_endline line)
    (List.sort String.compare (lines ()));
  exit status

let () =
  match Array.to_list Sys.argv with
  | [_; "checks"; program; seconds] ->
    lean_test := program;
    timeout := seconds;
    run_checks ()
  | _ :: "full-stdout" :: (_ :: _ as command) -> with_full_stdout command
  | [_; "on-terminal"; program] -> on_terminal program
  | [_; "turns"; mode] -> write_in_turns mode
  | [_; "feed-when-ready"] -> feed_when_ready ()
  | _ ->
    prerr_endline "usage: process_checks checks LEAN_TEST TIMEOUT";
    exit 2

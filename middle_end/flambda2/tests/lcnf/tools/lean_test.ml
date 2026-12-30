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

(* The parts of the tests of the Lean backend that a dune action cannot express:
   running a program under a time limit and recording how it ended, and
   comparing with Lean only when Lean is the release whose version the runtime
   reports. The checks and the reports on the functions of the Lean runtime and
   on the LCNF files are commands too, each in a module of its own. The usage
   message below describes the commands. *)

let usage =
  "usage: lean_test run [-timeout SECONDS] [-stdin FILE] [-args FILE]\n\
  \         [-normalise RULES -name TEST] [-must-exit] [-runs COUNT]\n\
  \         [-status FILE] [-stdout FILE] [-stderr FILE] -o PREFIX\n\
  \         PROGRAM [ARGUMENT...]\n\
  \       lean_test if-release TOOLCHAIN NAME COMMAND [ARGUMENT...]\n\
  \       lean_test extern-signatures ARGUMENT...\n\
  \       lean_test missing-externs ARGUMENT...\n\
  \       lean_test extern-coverage ARGUMENT...\n\
  \       lean_test lcnf-coverage ARGUMENT...\n\n\
   run: runs PROGRAM for at most SECONDS (by default 300) and writes its\n\
   standard output to PREFIX.stdout, its standard error to PREFIX.stderr and\n\
   the way in which it ended to PREFIX.status. The arguments of the program\n\
   are those given, then the lines of the file of -args. The standard input\n\
   is the file of -stdin, or empty. The standard error is normalised, with\n\
   the rules of the file RULES for TEST. With -must-exit, the command fails\n\
   unless the program exits; a program that dies from a signal runs again,\n\
   at most twice. With -status, -stdout or -stderr, the command fails\n\
   unless PREFIX.status, PREFIX.stdout or PREFIX.stderr is the same as\n\
   FILE, and prints the differences. With -runs, the program runs COUNT\n\
   times, each time in the same way, with PREFIX.1, PREFIX.2 and so on in\n\
   place of PREFIX, up to the first run that fails.\n\n\
   if-release: runs COMMAND if the Lean in use (LEAN, by default lean) is the\n\
   release named in the file TOOLCHAIN. Otherwise reports that the test NAME\n\
   is skipped.\n\n\
   extern-signatures, missing-externs: check the functions of the Lean\n\
   runtime against the Lean declarations that name them. extern-coverage,\n\
   lcnf-coverage: report what the test modules cover. Each of these commands\n\
   prints its usage when it is run without arguments."

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline ("lean_test: " ^ message);
      exit 2)
    fmt

(* How a program ended. *)
type ending =
  | Exited of int
  | Signalled of int
  | Timed_out
  | Not_run of string

(* The number of a signal on this system, given the number that OCaml uses for
   it. OCaml numbers the signals that it names with negative integers. *)
let system_signal signal =
  let named =
    [ Sys.sigabrt, 6;
      Sys.sigalrm, 14;
      Sys.sigfpe, 8;
      Sys.sighup, 1;
      Sys.sigill, 4;
      Sys.sigint, 2;
      Sys.sigkill, 9;
      Sys.sigpipe, 13;
      Sys.sigquit, 3;
      Sys.sigsegv, 11;
      Sys.sigterm, 15;
      Sys.sigtrap, 5 ]
  in
  match List.assoc_opt signal named with
  | Some number -> string_of_int number
  | None -> if signal > 0 then string_of_int signal else "unknown"

(* How a program ended, as PREFIX.status records it. The exit status that a
   shell reports cannot distinguish a program that exits with 142 from one
   stopped by an alarm, or a program that exits with 127 from one that was not
   found. *)
let describe = function
  | Exited status -> Printf.sprintf "exit %d" status
  | Signalled signal -> Printf.sprintf "signal %s" (system_signal signal)
  | Timed_out -> "timeout"
  | Not_run reason -> Printf.sprintf "not run: %s" reason

let rec restarting f =
  try f () with Unix.Unix_error (Unix.EINTR, _, _) -> restarting f

(* Runs a program with the given standard descriptors, for at most [timeout]
   seconds. The program runs in a new session, hence in a new process group,
   every process of which is killed on a time-out. Processes started by the
   program therefore do not outlive it. *)
let run_limited ~timeout ~stdin ~stdout ~stderr program arguments =
  (* Closed when the program starts. Written to if it cannot be started. *)
  let error_in, error_out = Unix.pipe ~cloexec:true () in
  match Unix.fork () with
  | 0 -> (
    Unix.close error_in;
    ignore (Unix.setsid () : int);
    Unix.dup2 stdin Unix.stdin;
    Unix.dup2 stdout Unix.stdout;
    Unix.dup2 stderr Unix.stderr;
    try Unix.execv program (Array.of_list (program :: arguments))
    with Unix.Unix_error (error, _, _) ->
      let message = Unix.error_message error in
      let length = String.length message in
      ignore (Unix.write_substring error_out message 0 length : int);
      Unix._exit 127)
  | pid -> (
    Unix.close error_out;
    let error = In_channel.input_all (Unix.in_channel_of_descr error_in) in
    Unix.close error_in;
    let deadline = Unix.gettimeofday () +. float_of_int timeout in
    (* The program is polled, since a handler of SIGALRM would have to be
       installed with [Sys.set_signal], which is unsafe with several domains. *)
    let rec wait delay =
      match restarting (fun () -> Unix.waitpid [Unix.WNOHANG] pid) with
      | 0, _ ->
        if Unix.gettimeofday () > deadline
        then (
          (try Unix.kill (-pid) Sys.sigkill
           with Unix.Unix_error _ -> (
             try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ()));
          let _, status = restarting (fun () -> Unix.waitpid [] pid) in
          true, status)
        else (
          Unix.sleepf delay;
          wait (Float.min 0.02 (2. *. delay)))
      | _, status -> false, status
    in
    let timed_out, status = wait 0.001 in
    if not (String.equal error "")
    then Not_run error
    else if timed_out
    then Timed_out
    else
      match status with
      | Unix.WEXITED status -> Exited status
      | Unix.WSIGNALED signal | Unix.WSTOPPED signal -> Signalled signal)

(* A frame of a backtrace: one that the OxCaml runtime prints, or one that Lean
   prints, which is a line of backtrace_symbols. With glibc such a line ends
   with the address in brackets. On macOS it is the number of the frame, the
   image, the address in 16 digits, then the symbol and the offset. *)
let frame =
  let digit = "[0-9a-f]" in
  let address = String.concat "" (List.init 16 (fun _ -> digit)) in
  Str.regexp
    ("^\\(Called from\\|Raised at\\|Re-raised at\\|Raised by primitive \
      operation at\\) \\|(.*) \\[0x[0-9a-f]+\\]$\\|^[0-9]+ +.*[^ \t] +0x"
   ^ address ^ " .* \\+ [0-9]+$")

(* The standard error of a program in the form used for comparison. The frames
   of a backtrace differ between the Lean and OxCaml runtimes, so each run of
   consecutive frames of either is replaced by the single line "(frames)".
   Whether a backtrace is printed is therefore still compared. The rules are
   then applied to the other lines. *)
let normalise rules text =
  let buffer = Buffer.create (String.length text) in
  let in_frames = ref false in
  let lines = String.split_on_char '\n' text in
  let count = List.length lines in
  List.iteri
    (fun i line ->
      (* The text after the last newline is a line only if it is not empty. *)
      let last = i = count - 1 in
      let ending = if last then "" else "\n" in
      if last && String.equal line ""
      then ()
      else if Line_rules.matches frame line
      then (
        if not !in_frames then Buffer.add_string buffer "(frames)\n";
        in_frames := true)
      else (
        in_frames := false;
        match Line_rules.apply rules line with
        | None -> ()
        | Some line ->
          Buffer.add_string buffer line;
          Buffer.add_string buffer ending))
    lines;
  Buffer.contents buffer

let write file text =
  Out_channel.with_open_bin file (fun out -> output_string out text)

(* Prints the differences between a file and what it must be. Returns whether
   there are none. *)
let same_contents ~wanted file =
  let diff =
    Unix.create_process "diff"
      [| "diff"; "-u"; wanted; file |]
      Unix.stdin Unix.stdout Unix.stderr
  in
  match restarting (fun () -> Unix.waitpid [] diff) with
  | _, Unix.WEXITED 0 -> true
  | _, Unix.WEXITED 1 -> false
  | _, (Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _) ->
    fail "diff failed"

(* How many times a program that must exit runs, if it dies from a signal each
   time. Such a program is compiled by Lean's native backend, and gives the
   outputs with which those of the OxCaml program are compared. In rare runs,
   the runtime of Lean aborts without a message: this was seen for Pipereads. *)
let max_attempts = 3

(* Runs the program once, or again if it must exit and dies from a signal. *)
let rec run_once ?(attempt = 1) ~timeout ~stdin ~rules ~must_exit ~prefix
    program arguments =
  let stderr_file = prefix ^ ".stderr" in
  let ending =
    (* The program receives these files as its standard streams only. A test may
       depend on the number of descriptors that its program has open. *)
    let stdin = Unix.openfile stdin [Unix.O_RDONLY; Unix.O_CLOEXEC] 0 in
    let create file =
      Unix.openfile file
        [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC; Unix.O_CLOEXEC]
        0o666
    in
    let stdout = create (prefix ^ ".stdout") in
    let stderr = create stderr_file in
    let ending =
      run_limited ~timeout ~stdin ~stdout ~stderr program arguments
    in
    List.iter Unix.close [stdin; stdout; stderr];
    ending
  in
  let printed = In_channel.with_open_bin stderr_file In_channel.input_all in
  write stderr_file (normalise rules printed);
  write (prefix ^ ".status") (describe ending ^ "\n");
  match ending with
  | Exited _ -> ()
  | Signalled signal when must_exit && attempt < max_attempts ->
    prerr_string printed;
    Printf.eprintf "lean_test: %s died from signal %s, and runs again\n%!"
      program (system_signal signal);
    run_once ~attempt:(attempt + 1) ~timeout ~stdin ~rules ~must_exit ~prefix
      program arguments
  | Signalled _ | Timed_out | Not_run _ ->
    if must_exit
    then (
      prerr_string printed;
      let how =
        match ending with
        | Exited status -> Printf.sprintf "exited %d" status
        | Signalled signal ->
          Printf.sprintf "died from signal %s" (system_signal signal)
        | Timed_out -> Printf.sprintf "timed out after %d s" timeout
        | Not_run reason -> Printf.sprintf "could not be run (%s)" reason
      in
      Printf.eprintf "lean_test: %s %s\n" program how;
      exit 1)

let run arguments =
  let timeout = ref 300 in
  let stdin = ref "/dev/null" in
  let extra_arguments = ref None in
  let rules = ref None in
  let name = ref "" in
  let must_exit = ref false in
  let runs = ref None in
  let status = ref None in
  let stdout = ref None in
  let stderr = ref None in
  let prefix = ref None in
  let positive reference count =
    if count <= 0
    then raise (Arg.Bad "the argument must be a positive integer")
    else reference count
  in
  let options =
    [ ( "-timeout",
        Arg.Int (positive (fun seconds -> timeout := seconds)),
        "SECONDS The time limit of a run" );
      "-stdin", Arg.Set_string stdin, "FILE The standard input";
      "-args", Inputs.set extra_arguments, "FILE More arguments, one per line";
      "-normalise", Inputs.set rules, "RULES The rules for the standard error";
      "-name", Arg.Set_string name, "TEST The test whose rules apply";
      "-must-exit", Arg.Set must_exit, " Fail unless the program exits";
      ( "-runs",
        Arg.Int (positive (fun count -> runs := Some count)),
        "COUNT Run the program several times" );
      "-status", Inputs.set status, "FILE The expected PREFIX.status";
      "-stdout", Inputs.set stdout, "FILE The expected PREFIX.stdout";
      "-stderr", Inputs.set stderr, "FILE The expected PREFIX.stderr";
      "-o", Inputs.set prefix, "PREFIX The prefix of the output files" ]
  in
  let program, arguments =
    Inputs.options_and_command ~usage options arguments
  in
  let prefix =
    match !prefix with Some prefix -> prefix | None -> fail "%s" usage
  in
  let arguments =
    arguments
    @
    match !extra_arguments with
    | Some file -> In_channel.with_open_bin file In_channel.input_lines
    | None -> []
  in
  let rules =
    match !rules with Some file -> Line_rules.read file !name | None -> []
  in
  let run_and_compare prefix =
    run_once ~timeout:!timeout ~stdin:!stdin ~rules ~must_exit:!must_exit
      ~prefix program arguments;
    let same =
      List.map
        (fun (wanted, extension) ->
          match !wanted with
          | None -> true
          | Some wanted -> same_contents ~wanted (prefix ^ extension))
        [status, ".status"; stdout, ".stdout"; stderr, ".stderr"]
    in
    if not (List.for_all Fun.id same) then exit 1
  in
  match !runs with
  | None -> run_and_compare prefix
  | Some count ->
    for number = 1 to count do
      run_and_compare (Printf.sprintf "%s.%d" prefix number)
    done

(* The runtime reports the version of the release of Lean named in lean/VERSION
   (see "Version" in lean/doc/LEAN-SEMANTIC-DIFFERENCES.md). A Lean built from
   source reports another version. *)
let if_release toolchain name command =
  let release =
    let line =
      String.trim (In_channel.with_open_text toolchain In_channel.input_all)
    in
    let release =
      match String.rindex_opt line ':' with
      | Some colon ->
        String.sub line (colon + 1) (String.length line - colon - 1)
      | None -> line
    in
    if String.starts_with ~prefix:"v" release
    then String.sub release 1 (String.length release - 1)
    else release
  in
  let lean = Option.value (Sys.getenv_opt "LEAN") ~default:"lean" in
  let version =
    let output = Unix.open_process_args_in lean [| lean; "--version" |] in
    let version = In_channel.input_all output in
    match Unix.close_process_in output with
    | Unix.WEXITED 0 -> version
    | Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _ ->
      fail "%s --version failed" lean
  in
  let is_release =
    List.exists
      (fun before ->
        Line_rules.matches (Str.regexp_string (before ^ release ^ ",")) version)
      [" "; "-"]
  in
  if is_release
  then
    match command with
    | program :: _ -> Unix.execvp program (Array.of_list command)
    | [] -> fail "%s" usage
  else
    Printf.printf
      "SKIP %s: %s is not the release %s of Lean, the version of which the \
       runtime reports\n"
      name lean release

let () =
  match Array.to_list Sys.argv with
  | _ :: "run" :: arguments -> run arguments
  | _ :: "if-release" :: toolchain :: name :: command ->
    if_release toolchain name command
  | _ :: "extern-signatures" :: arguments -> Extern_signatures.run arguments
  | _ :: "missing-externs" :: arguments -> Missing_externs.run arguments
  | _ :: "extern-coverage" :: arguments -> Extern_coverage.run arguments
  | _ :: "lcnf-coverage" :: arguments -> Lcnf_coverage.run arguments
  | _ :: "lean-repository" :: arguments -> Lean_repository.main arguments
  | _ :: "png" :: files -> Png.main files
  | _ -> fail "%s" usage

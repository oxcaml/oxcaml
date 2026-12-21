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

let usage =
  "usage: lean_test lean-repository check -name PROGRAM [-exit FILE]\n\
  \         [-may-abort] [-expected FILE | -unchecked]\n\
  \         [-rules RULES] [-strip-trailing-cr] PREFIX\n\
  \       lean_test lean-repository known-failure PROGRAM DIAGNOSIS\n\
  \         COMMAND [ARGUMENT...]\n\n\
   check: checks a run of PROGRAM, a program of Lean's repository, as Lean's\n\
   test suite does. lean_test run has written how the program ended to\n\
   PREFIX.status and its standard output and error, together, to\n\
   PREFIX.stdout. The program must exit with the status that the file of\n\
   -exit contains, by default 0. The status nonzero stands for any status\n\
   from 1 to 255 and, with -may-abort, for SIGABRT. The output must be the\n\
   contents of the file of -expected, or empty if there is none. With\n\
   -unchecked, any output is accepted. The rules of the file RULES for\n\
   PROGRAM, in the format of the option -normalise of lean_test run, are\n\
   applied to each line of the output and of the expected output. With\n\
   -strip-trailing-cr, a carriage return at the end of a line is ignored.\n\n\
   known-failure: runs COMMAND, which is expected to fail because of the\n\
   defect DIAGNOSIS. Fails if COMMAND succeeds."

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline ("lean_test: " ^ message);
      exit 2)
    fmt

let read file = In_channel.with_open_bin file In_channel.input_all

(* A rule of the file of -rules, for the lines of the output of one program. *)
type rule =
  | Replace of Str.regexp * string
  | Drop of Str.regexp

(* The rules for the program [name] in [file], which is in the format of
   ../stderr.rules. *)
let read_rules file name =
  In_channel.with_open_text file In_channel.input_lines
  |> List.filter_map (fun line ->
      let line = String.trim line in
      if String.equal line "" || line.[0] = '#'
      then None
      else
        let rule program =
          if String.equal program name then Option.some else fun _ -> None
        in
        try
          Scanf.sscanf line "%s replace %S %S%!" (fun program regexp text ->
              rule program (Replace (Str.regexp regexp, text)))
        with Scanf.Scan_failure _ | End_of_file -> (
          try
            Scanf.sscanf line "%s drop %S%!" (fun program regexp ->
                rule program (Drop (Str.regexp regexp)))
          with Scanf.Scan_failure _ | End_of_file ->
            fail "%s: cannot read the rule %S" file line))

let matches regexp line =
  match Str.search_forward regexp line 0 with
  | (_ : int) -> true
  | exception Not_found -> false

(* The text with the rules applied to each of its lines. *)
let apply rules text =
  String.split_on_char '\n' text
  |> List.filter_map (fun line ->
      let dropped =
        List.exists
          (function Drop regexp -> matches regexp line | Replace _ -> false)
          rules
      in
      if dropped
      then None
      else
        Some
          (List.fold_left
             (fun line -> function
               | Replace (regexp, text) -> Str.global_replace regexp text line
               | Drop _ -> line)
             line rules))
  |> String.concat "\n"

(* Timings vary. Lean's test suite replaces the value and the unit of each
   measurement that a program prints (normalize_measurements in tests/util.sh of
   Lean's repository). *)
let measurement =
  let word = "[^ \t\n\011\012\r]+" in
  Replace
    ( Str.regexp
        (Printf.sprintf "^measurement: \\(%s\\) %s\\( %s\\)?$" word word word),
      "measurement: \\1 ..." )

(* Whether the two texts are the same, as diff finds with the given options.
   Prints their differences otherwise. *)
let same ~options ~expected_name ~expected ~name printed =
  let write text =
    let file = Filename.temp_file "lean_test" ".out" in
    Out_channel.with_open_bin file (fun out -> output_string out text);
    file
  in
  let expected_file = write expected in
  let printed_file = write printed in
  let status =
    Sys.command
      (Filename.quote_command "diff"
         (["-u"] @ options
         @ [ "--label";
             expected_name;
             "--label";
             "the output of " ^ name;
             expected_file;
             printed_file ]))
  in
  Sys.remove expected_file;
  Sys.remove printed_file;
  match status with 0 -> true | 1 -> false | _ -> fail "diff failed"

type wanted_output =
  | Empty
  | Contents_of of string
  | Unchecked

let check arguments =
  let name = ref None in
  let exit_file = ref None in
  let may_abort = ref false in
  let wanted_output = ref Empty in
  let rules = ref None in
  let diff_options = ref [] in
  let rec options = function
    | "-name" :: program :: rest ->
      name := Some program;
      options rest
    | "-exit" :: file :: rest ->
      exit_file := Some file;
      options rest
    | "-may-abort" :: rest ->
      may_abort := true;
      options rest
    | "-expected" :: file :: rest ->
      wanted_output := Contents_of file;
      options rest
    | "-unchecked" :: rest ->
      wanted_output := Unchecked;
      options rest
    | "-rules" :: file :: rest ->
      rules := Some file;
      options rest
    | "-strip-trailing-cr" :: rest ->
      diff_options := ["--strip-trailing-cr"];
      options rest
    | [prefix] when String.length prefix > 0 && prefix.[0] <> '-' -> prefix
    | _ -> fail "%s" usage
  in
  let prefix = options arguments in
  let name = match !name with Some name -> name | None -> fail "%s" usage in
  let rules =
    match !rules with Some file -> read_rules file name | None -> []
  in
  let passed = ref true in
  let wrong fmt =
    Printf.ksprintf
      (fun message ->
        passed := false;
        Printf.printf "%s: %s\n%!" name message)
      fmt
  in
  let printed = apply (measurement :: rules) (read (prefix ^ ".stdout")) in
  (match !wanted_output with
  | Unchecked -> ()
  | Empty ->
    if not (String.equal printed "")
    then
      wrong
        "the program prints this, and Lean's test suite expects no output:\n%s"
        printed
  | Contents_of file ->
    let expected_name = Filename.basename file in
    if
      not
        (same ~options:!diff_options ~expected_name
           ~expected:(apply rules (read file))
           ~name printed)
    then wrong "the output of the program differs from %s" expected_name);
  let ending = String.trim (read (prefix ^ ".status")) in
  let expected =
    match !exit_file with Some file -> String.trim (read file) | None -> "0"
  in
  let as_expected, expected =
    if String.equal expected "nonzero"
    then
      ( String.starts_with ~prefix:"exit " ending
        && not (String.equal ending "exit 0")
        || (!may_abort && String.equal ending "signal 6"),
        "an exit with a status from 1 to 255"
        ^ if !may_abort then ", or signal 6" else "" )
    else String.equal ending ("exit " ^ expected), "exit " ^ expected
  in
  if not as_expected
  then wrong "the program ended with \"%s\", expected %s" ending expected;
  if not !passed then exit 1

let known_failure name diagnosis command =
  let null = Unix.openfile "/dev/null" [Unix.O_RDWR] 0 in
  let pid =
    Unix.create_process (List.hd command) (Array.of_list command) null null null
  in
  match Unix.waitpid [] pid with
  | _, Unix.WEXITED 0 ->
    Printf.printf "UNEXPECTED PASS %s (known failure: %s)\n" name diagnosis;
    exit 1
  | _, (Unix.WEXITED _ | Unix.WSIGNALED _ | Unix.WSTOPPED _) ->
    Printf.printf "KNOWN FAILURE %s: %s\n" name diagnosis

let main = function
  | "check" :: arguments -> check arguments
  | "known-failure" :: name :: diagnosis :: (_ :: _ as command) ->
    known_failure name diagnosis command
  | _ -> fail "%s" usage

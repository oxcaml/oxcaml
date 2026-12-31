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

(* Writes the dune rules of the programs of Lean's repository: the compile tests
   (tests/compile there) and the benchmark programs (tests/compile_bench). The
   command runs in the directory lean_repository, whose dune file describes what
   it reads. Its arguments are the time limit of a program, in seconds, and the
   value of LEAN_TEST_IMPORT_ALL, which is empty unless the programs that import
   all of Lean are to run. It writes compile.dune and compile_bench.dune, which
   the dune files of the directories of these names include, and
   library_modules, which lists the modules of the Lean library against which
   the programs are compiled.

   Each program that is run has rules that copy its source under the name of a
   unit, compile it, link it, and run and check it under the alias
   runtest-lean-driver. A program that is listed as a known failure has one rule
   instead, which reports the program if these steps all succeed. *)

let ( / ) = Filename.concat

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline ("gen_lean_repository: " ^ message);
      exit 2)
    fmt

(* The copy of the directory tests of Lean's repository. *)
let tests = "tests"

(* Paths from the directory of a suite, where its rules are. *)
let lean_test = "%{exe:../../tools/lean_test.exe}"

let library = "../lean_lib"

let backend = "../../lean_backend.key"

let run_program = "../run_program.sh"

let rules_of_output = "../compile_tests.normalise"

(* The rules depend on this file and not on the library, as those of the test
   modules do (see gen_dune.ml). *)
let key = library ^ ".key"

type suite =
  | Compile
  | Compile_bench

let directory = function
  | Compile -> "compile"
  | Compile_bench -> "compile_bench"

(* The source of a program is compiled under the name of a unit that starts with
   this prefix, since the names of some programs start with a digit. *)
let prefix = function Compile -> "Compile_" | Compile_bench -> "Bench_"

let flags = function
  | Compile -> ["-O3"; "-dflambda-invariants"; "-flambda2-kind-checks"]
  | Compile_bench -> ["-O3"]

(* The programs that Lean aborts (SIGABRT) when their stack overflows, as the
   OxCaml runtime also does. *)
let aborting = ["StackOverflow"; "StackOverflowTask"]

(* The words of a text, which white space separates. *)
let words line =
  List.filter
    (fun word -> not (String.equal word ""))
    (String.split_on_char ' '
       (String.map (function '\t' | '\n' | '\r' -> ' ' | c -> c) line))

(* The programs that a list names, each with the rest of its line. A line of a
   list that is neither empty nor a comment starts with the name of a
   program. *)
let read_list file =
  List.filter_map
    (fun line ->
      match words line with
      | [] -> None
      | name :: _ when name.[0] = '#' -> None
      | name :: rest -> Some (name, String.concat " " rest))
    (In_channel.with_open_text file In_channel.input_lines)

(* The lists of the directory lean_repository, whose dune file describes
   them. *)
let skipped =
  let compile = read_list "compile_tests.skip" in
  let compile_bench = read_list "benchmarks.skip" in
  function Compile -> compile | Compile_bench -> compile_bench

let known_failures =
  let compile = read_list "compile_tests.known_failures" in
  function Compile -> compile | Compile_bench -> []

let slow =
  let compile = read_list "compile_tests.slow" in
  function Compile -> compile | Compile_bench -> []

(* The programs that are run only if the programs that import all of Lean are to
   run, each with the reason printed when it is skipped. *)
let importing_all =
  let compile = read_list "compile_tests.import_all" in
  function Compile -> compile | Compile_bench -> []

(* The text of a Lean file without its comments. Only the part before the first
   declaration is used, so string literals need no care. *)
let without_comments text =
  let length = String.length text in
  let buffer = Buffer.create length in
  let starts i pair =
    i + 1 < length && text.[i] = pair.[0] && text.[i + 1] = pair.[1]
  in
  let rec code i =
    if i < length
    then
      if starts i "--"
      then line i
      else if starts i "/-"
      then block 1 (i + 2)
      else (
        Buffer.add_char buffer text.[i];
        code (i + 1))
  and line i =
    if i < length then if text.[i] = '\n' then code i else line (i + 1)
  and block depth i =
    if i < length
    then
      if starts i "/-"
      then block (depth + 1) (i + 2)
      else if starts i "-/"
      then
        if depth = 1
        then (
          Buffer.add_char buffer ' ';
          code (i + 2))
        else block (depth - 1) (i + 2)
      else block depth (i + 1)
  in
  code 0;
  Buffer.contents buffer

(* Whether a Lean file starts with [module], and the modules that it imports,
   apart from Init. *)
let header file =
  let words =
    words
      (without_comments (In_channel.with_open_bin file In_channel.input_all))
  in
  let lean_module, words =
    match words with "module" :: rest -> true, rest | _ -> false, words
  in
  let words = match words with "prelude" :: rest -> rest | _ -> words in
  let rec imports = function
    | ("public" | "private" | "meta") :: rest -> imports rest
    | "import" :: "all" :: name :: rest | "import" :: name :: rest ->
      name :: imports rest
    | _ -> []
  in
  lean_module, imports words

type program =
  { suite : suite;
    name : string;
    unit_name : string;
    lean_module : bool;
    imports : string list;
    scheduling_matters : bool; (* See scheduling.mli. *)
    files : string list
  }

(* The path of a file of the program in the copy of Lean's repository, from the
   directory of the suite. *)
let file_of program extension =
  ".." / tests / directory program.suite / (program.name ^ ".lean" ^ extension)

let has program extension =
  List.mem (program.name ^ ".lean" ^ extension) program.files

let programs suite =
  let dir = tests / directory suite in
  let files = List.sort String.compare (Array.to_list (Sys.readdir dir)) in
  List.filter_map
    (fun file ->
      if
        Filename.check_suffix file ".lean"
        && not (Sys.is_directory (dir / file))
      then (
        let name = Filename.chop_suffix file ".lean" in
        let valid = function
          | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' | '-' -> true
          | _ -> false
        in
        if not (String.for_all valid name)
        then fail "%s: the name has an unexpected character" file;
        let lean_module, imports = header (dir / file) in
        let unit_name =
          prefix suite ^ String.map (function '.' | '-' -> '_' | c -> c) name
        in
        let scheduling_matters =
          Scheduling.matters
            (In_channel.with_open_bin (dir / file) In_channel.input_all)
        in
        Some
          { suite;
            name;
            unit_name;
            lean_module;
            imports;
            scheduling_matters;
            files
          })
      else None)
    files

(* Lean's test suite compiles a program unless marker files beside it show that
   Lean only interprets it. *)
let not_compiled program =
  if has program ".do_compile_test"
  then false
  else if has program ".no_compile_test"
  then true
  else if has program ".do_compile"
  then false
  else has program ".no_compile"

(* The reason for which a program is not run, if it is not. *)
let reason_to_skip ~import_all program =
  let listed =
    match List.assoc_opt program.name (skipped program.suite) with
    | Some reason -> Some reason
    | None ->
      if import_all
      then None
      else List.assoc_opt program.name (importing_all program.suite)
  in
  match program.suite with
  | Compile when not_compiled program ->
    Some (Option.value listed ~default:"Lean only interprets it")
  | Compile | Compile_bench -> listed

(* A string of a dune file. With [~literal:true], the string contains no
   variable. *)
let quoted ?(literal = false) text =
  let buffer = Buffer.create (String.length text + 2) in
  Buffer.add_char buffer '"';
  String.iteri
    (fun i c ->
      match c with
      | '"' | '\\' ->
        Buffer.add_char buffer '\\';
        Buffer.add_char buffer c
      | '\n' -> Buffer.add_string buffer "\\n"
      | '%' when literal && i + 1 < String.length text && text.[i + 1] = '{' ->
        Buffer.add_string buffer "\\%"
      | c -> Buffer.add_char buffer c)
    text;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

(* A command of an action, which runs in the directory of the suite or in a
   directory below it. The words of a command are file names, options and
   variables of dune, so they need no quoting. *)
type step =
  { dir : string option;
    command : string list
  }

let step ?dir command = { dir; command }

let action { dir; command } =
  let run = Printf.sprintf "(run %s)" (String.concat " " command) in
  match dir with
  | None -> run
  | Some dir -> Printf.sprintf "(chdir %s %s)" dir run

(* The steps as one command of the shell, which fails at the first step that
   fails. A variable of dune can expand to a path that needs quoting. *)
let shell steps =
  String.concat " && "
    (List.map
       (fun { dir; command } ->
         let command =
           String.concat " "
             (List.map
                (fun word ->
                  if String.starts_with ~prefix:"%{" word
                  then "'" ^ word ^ "'"
                  else word)
                command)
         in
         match dir with
         | None -> command
         | Some dir -> Printf.sprintf "(cd %s && %s)" dir command)
       steps)

let rule buffer fields =
  Buffer.add_string buffer "(rule\n";
  List.iter (fun field -> Printf.bprintf buffer " %s\n" field) fields;
  Buffer.add_string buffer ")\n\n"

let field name items = Printf.sprintf "(%s %s)" name (String.concat " " items)

let progn steps =
  Printf.sprintf "(action\n  (progn\n%s))"
    (String.concat "\n" (List.map (fun step -> "   " ^ action step) steps))

let source program = program.unit_name ^ ".lean"

let executable program = program.unit_name ^ ".exe"

(* The files that the compilation of a Lean module against a library writes (see
   "Compiling under a build system" in lean/doc/LEAN-USER-GUIDE.md). *)
let compiled program =
  List.map
    (fun extension -> program.unit_name ^ extension)
    ([ ".cmi";
       ".cmx";
       ".o";
       ".olean";
       ".lcnf";
       ".mli";
       ".lean-deps";
       ".lean-user" ]
    @
    if program.lean_module
    then [".olean.server"; ".olean.private"; ".ir"; ".ir.sig"]
    else [])

(* The files of a unit that a link reads. *)
let linked program =
  List.map
    (fun extension -> program.unit_name ^ extension)
    [".cmi"; ".cmx"; ".o"; ".lean-user"]

let copy_source program = step ["cp"; file_of program ""; source program]

let ocamlopt_lean program arguments =
  step
    (("ocamlopt_lean" :: flags program.suite)
    @ ["-lean-library"; library] @ arguments)

(* Lean's linters report unused variables in many of the programs. Lean's test
   suite does not look at these warnings. *)
let compile program =
  ocamlopt_lean program
    (["-leanopt"; "-Dlinter.all=false"]
    @ (if program.lean_module then ["-lean-module"] else [])
    @ ["-c"; source program])

let link program =
  ocamlopt_lean program ["-o"; executable program; program.unit_name ^ ".cmx"]

(* The time limit of a program: that of the command, multiplied by the number
   that the list of slow programs gives for the program. *)
let time_limit ~timeout program =
  match List.assoc_opt program.name (slow program.suite) with
  | None -> timeout
  | Some line -> (
    match words line with
    | factor :: _ when Option.is_some (int_of_string_opt factor) ->
      timeout * int_of_string factor
    | _ -> fail "the list of slow programs gives no number for %s" program.name)

(* The files that the run of a program writes, apart from the files that its
   program writes in the directory where it runs. *)
let outputs program =
  List.map
    (fun extension -> program.unit_name ^ extension)
    ([".status"; ".stdout"; ".stderr"]
    @ match program.suite with Compile -> [".exit"] | Compile_bench -> [])

(* What the steps of [run_and_check] depend on, apart from the executable. *)
let read_by_run program =
  [".." / tests; run_program]
  @
  match program.suite with
  | Compile -> [rules_of_output]
  | Compile_bench -> ["(env_var OCAMLRUNPARAM)"]

(* Runs the program in a copy of its directory of Lean's repository, since a
   program can read the files there and write others, then checks how it ended
   and what it printed. run_program.sh describes how a program of each suite
   runs. *)
let run_and_check ~timeout program =
  let pile = "pile" in
  let script extension =
    if has program extension
    then [step ~dir:pile ["bash"; "--"; program.name ^ ".lean" ^ extension]]
    else []
  in
  let wanted_output ~unchecked =
    if has program unchecked
    then ["-unchecked"]
    else if has program ".out.expected"
    then ["-expected"; file_of program ".out.expected"]
    else []
  in
  let check options =
    step
      ([lean_test; "lean-repository"; "check"; "-name"; program.name]
      @ options @ [program.unit_name])
  in
  [ step ["cp"; "-R"; "-L"; ".." / tests / directory program.suite; pile];
    step ["chmod"; "-R"; "u+w"; pile] ]
  @ (match program.suite with
    | Compile -> script ".before.sh"
    | Compile_bench -> [])
  @ [ step
        [ lean_test;
          "run";
          "-timeout";
          string_of_int (time_limit ~timeout program);
          "-o";
          program.unit_name;
          "%{bin:bash}";
          run_program;
          directory program.suite;
          program.name;
          program.unit_name ] ]
  @
  match program.suite with
  | Compile ->
    check
      (["-exit"; program.unit_name ^ ".exit"]
      @ (if List.mem program.name aborting then ["-may-abort"] else [])
      @ ["-rules"; rules_of_output; "-strip-trailing-cr"]
      @ wanted_output ~unchecked:".out.ignored")
    :: script ".after.sh"
  | Compile_bench -> [check (wanted_output ~unchecked:".no_test")]

(* The programs whose behaviour depends on scheduling run one at a time, as
   those of the test modules do. *)
let one_at_a_time program =
  if program.scheduling_matters then ["(locks ../../test_program)"] else []

let test buffer ~timeout program =
  rule buffer
    [ field "targets" [source program];
      field "deps" [".." / tests];
      "(action " ^ action (copy_source program) ^ ")" ];
  rule buffer
    [ field "targets" (compiled program);
      field "deps" [source program; key; backend; "(sandbox preserve_file_kind)"];
      "(action " ^ action (compile program) ^ ")" ];
  rule buffer
    [ field "targets" [executable program];
      field "deps"
        ([key; backend; "(sandbox preserve_file_kind)"] @ linked program);
      "(action " ^ action (link program) ^ ")" ];
  rule buffer
    ([ "(alias runtest-lean-driver)";
       field "targets" (outputs program);
       field "deps"
         ((executable program :: read_by_run program) @ ["(sandbox always)"]) ]
    @ one_at_a_time program
    @ [progn (run_and_check ~timeout program)])

(* The same steps as one command, which [lean_test] expects to fail. *)
let known_failure buffer ~timeout program diagnosis =
  rule buffer
    ([ "(alias runtest-lean-driver)";
       field "deps"
         ([key; backend; "%{bin:ocamlopt_lean}"]
         @ read_by_run program @ ["(sandbox always)"]) ]
    @ one_at_a_time program
    @ [ Printf.sprintf
          "(action\n\
          \  (run %s lean-repository known-failure %s %s %%{bin:sh} -c\n\
          \   %s))"
          lean_test program.name
          (quoted ~literal:true diagnosis)
          (quoted
             (shell
                ([copy_source program; compile program; link program]
                @ run_and_check ~timeout program))) ])

let skip buffer program reason =
  rule buffer
    [ "(alias runtest-lean-driver)";
      Printf.sprintf "(action (echo %s))"
        (quoted ~literal:true
           (Printf.sprintf "SKIP %s: %s\n" program.name reason)) ]

(* Writes the rules of a suite. Returns the modules of Lean's libraries that the
   programs that are run import. *)
let generate ~timeout ~import_all suite =
  let buffer = Buffer.create 65536 in
  let programs = programs suite in
  let run =
    List.filter
      (fun program -> Option.is_none (reason_to_skip ~import_all program))
      programs
  in
  Printf.bprintf buffer
    "; Generated by ../tools/gen_lean_repository.exe.\n\
     ; %d programs of tests/%s of Lean's repository are run and %d are \
     skipped.\n\n"
    (List.length run) (directory suite)
    (List.length programs - List.length run);
  List.iter
    (fun program ->
      Printf.bprintf buffer "; %s\n\n" program.name;
      match reason_to_skip ~import_all program with
      | Some reason -> skip buffer program reason
      | None -> (
        match List.assoc_opt program.name (known_failures suite) with
        | Some diagnosis -> known_failure buffer ~timeout program diagnosis
        | None -> test buffer ~timeout program))
    programs;
  Out_channel.with_open_text
    (directory suite ^ ".dune")
    (fun out -> Buffer.output_buffer out buffer);
  List.concat_map (fun program -> program.imports) run

let () =
  let timeout, import_all =
    match Sys.argv with
    | [| _; timeout; import_all |] -> (
      match int_of_string_opt timeout with
      | Some timeout when timeout > 0 ->
        timeout, not (String.equal import_all "")
      | Some _ | None ->
        fail "the time limit must be a positive integer; it is '%s'" timeout)
    | _ -> fail "usage: gen_lean_repository TIMEOUT IMPORT_ALL"
  in
  let imports =
    List.concat_map (generate ~timeout ~import_all) [Compile; Compile_bench]
  in
  (* A module compiled against a library must find there every module of Lean's
     libraries that it imports. Init is first, as every module imports it. *)
  let modules =
    "Init"
    :: List.filter
         (fun name -> not (String.equal name "Init"))
         (List.sort_uniq String.compare imports)
  in
  Out_channel.with_open_text "library_modules" (fun out ->
      output_string out (String.concat "," modules))

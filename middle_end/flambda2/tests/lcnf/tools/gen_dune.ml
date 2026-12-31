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

(* Prints the dune rules of the Lean test modules: the contents of dune.inc. The
   arguments are the files of the directory of the tests that the rules depend
   on: the Lean modules, and the files NAME.args, NAME.stdin,
   NAME.stdout.expected and NAME.stderr.expected of the tests, with those of the
   latter two that are for one system.

   A test is a Lean module that defines either [results : List String], whose
   elements are printed, or [main]. Each test is compiled by OxCaml and by
   Lean's native backend (lean -c, then leanc). Both programs run with the
   arguments listed in NAME.args, one per line, and with NAME.stdin as their
   standard input, if these files exist. The exit status, the standard output
   and the standard error of the OxCaml program must be those of the native
   program. The standard error of both is normalised first (see lean_test.ml).

   A test of a difference from Lean that lean/doc/LEAN-SEMANTIC-DIFFERENCES.md
   describes has a file NAME.stdout.expected or NAME.stderr.expected. The output
   of the OxCaml program on that stream is compared with the contents of the
   file, and not with the output of Lean. A difference that only exists on one
   system has a file with the name of the system, as uname -s prints it, such as
   NAME.stdout.expected-Darwin, which takes precedence there.

   A module that is not a test is one that tests import.

   A test that imports all of Lean runs only if LEAN_TEST_IMPORT_ALL is set and
   not empty (see [imports_all]).

   The programs of the tests whose behaviour depends on the garbage collector or
   on the scheduling of tasks and processes also run several times each with
   settings of the OxCaml runtime that make collections far more frequent than
   usual (see [stress]). *)

(* The options that select how OxCaml compiles the test modules, and the name of
   the Lean library against which they are compiled. *)
type variant =
  { subdir : string option;
    flags : string;
    library : string;
    tests : string list option (* Every test, if [None]. *)
  }

let checks = "-dflambda-invariants -flambda2-kind-checks"

let variants =
  [ { subdir = None;
      flags = "-O3 " ^ checks;
      library = "lean_lib";
      tests = None
    };
    (* A sample of the tests also runs with -O2 and -g. *)
    { subdir = Some "with_O2";
      flags = "-O2 -g " ^ checks;
      library = "lean_lib_g";
      tests =
        Some
          [ "Arrays";
            "Bignats";
            "Closures";
            "Ctorindices";
            "Data";
            "Fixedwidth";
            "Floats";
            "Inits";
            "Layouts";
            "Panics";
            "Programs";
            "Scalars";
            "Strings";
            "Tasks" ]
    } ]

(* The tests that are compared with Lean only if Lean is the release named in
   lean/VERSION. The runtime reports the version of that release (see "Version"
   in lean/doc/LEAN-SEMANTIC-DIFFERENCES.md), and a Lean built from source
   reports another. *)
let needs_release = ["Versions"]

(* The tests that import all of Lean. Such a test is linked with every module of
   Lean's library that has initialisers, and with each module that it refers to,
   about 1,570 in all. It is compiled against a library of its own, which
   contains all of Lean and takes about an hour and 18 GB of memory to build.
   The rules of the test and of that library therefore exist only if
   LEAN_TEST_IMPORT_ALL is set and not empty. *)
let imports_all = ["Importall"]

let import_all_library = "lean_lib_all"

let import_all_is_set = "(<> %{env:LEAN_TEST_IMPORT_ALL=} \"\")"

let import_all_is_not_set = "(= %{env:LEAN_TEST_IMPORT_ALL=} \"\")"

type kind =
  | Results
  | Main
  | Imported

type lean_module =
  { name : string;
    kind : kind;
    imports : string list;
        (* The modules of the directory that the module imports, directly. *)
    library_imports : string list
        (* The modules of Lean's libraries that the module imports. *)
  }

let files = List.map Filename.basename (List.tl (Array.to_list Sys.argv))

let exists file = List.mem file files

let read name =
  let lines =
    In_channel.with_open_text (name ^ ".lean") In_channel.input_lines
  in
  let defines prefix = List.exists (String.starts_with ~prefix) lines in
  let kind =
    if defines "def results "
    then Results
    else if
      defines "def main " || defines "unsafe def main "
      || defines "partial def main "
    then Main
    else Imported
  in
  let imported =
    List.filter_map
      (fun line ->
        match String.split_on_char ' ' line with
        | ["import"; imported] -> Some imported
        | _ -> None)
      lines
  in
  let imports, library_imports =
    List.partition (fun imported -> exists (imported ^ ".lean")) imported
  in
  { name; kind; imports; library_imports }

let modules =
  List.filter_map
    (fun file ->
      if Filename.check_suffix file ".lean"
      then Some (read (Filename.chop_suffix file ".lean"))
      else None)
    (List.sort String.compare files)

let find name = List.find (fun m -> String.equal m.name name) modules

let imports_all m = List.mem m.name imports_all

(* The conditions under which the rules of the module [m] exist. *)
let conditions m = if imports_all m then [import_all_is_set] else []

(* The module [m] after the modules that it imports, directly or indirectly,
   each once. This is the order in which their units are linked. *)
let with_imports m =
  let rec add order m =
    if List.mem m.name order
    then order
    else m.name :: List.fold_left add order (List.map find m.imports)
  in
  List.rev (add [] m)

let imports m =
  List.filter (fun name -> not (String.equal name m.name)) (with_imports m)

(* [field name items] is the field [(name items...)] of a stanza, on as many
   lines as its items need. *)
let field name items =
  let buffer = Buffer.create 80 in
  let column = ref 0 in
  let add text =
    Buffer.add_string buffer text;
    column := !column + String.length text
  in
  add (" (" ^ name);
  List.iter
    (fun item ->
      if !column + 1 + String.length item > 78
      then (
        Buffer.add_string buffer "\n ";
        column := 1);
      add (" " ^ item))
    items;
  Buffer.add_string buffer ")";
  Buffer.contents buffer

(* A rule of the main context. If [conditions] are given, the rule exists only
   where they all hold. *)
let rule ?(conditions = []) fields =
  let main = "(= %{context_name} main)" in
  let enabled =
    match conditions with
    | [] -> [main]
    | _ :: _ -> ["(and " ^ String.concat " " (main :: conditions) ^ ")"]
  in
  print_string "(rule\n";
  print_string (String.concat "\n" (field "enabled_if" enabled :: fields));
  print_string ")\n\n"

let run_action items = " (action\n " ^ field "run" items ^ ")"

let files_of names extensions =
  List.concat_map
    (fun name -> List.map (fun extension -> name ^ extension) extensions)
    names

(* The files that the compilation of a Lean module against a library writes, by
   extension. A module that imports it reads them. *)
let unit_extensions =
  [".cmi"; ".cmx"; ".o"; ".olean"; ".lcnf"; ".mli"; ".lean-deps"; ".lean-user"]

(* The files of a unit that a link reads. *)
let linked_extensions = [".cmi"; ".cmx"; ".o"; ".lean-user"]

let in_subdir subdir print =
  match subdir with
  | None -> print ()
  | Some subdir ->
    Printf.printf "(subdir\n %s\n\n" subdir;
    print ();
    print_string ")\n\n"

(* The path, from the directory of a variant, of a file of the directory of the
   tests. *)
let source variant file =
  match variant.subdir with None -> file | Some _ -> "../" ^ file

(* The file that changes when the compiler, the runtime or the exporter of the
   build changes, or Lean does (see dune). *)
let backend variant = source variant "lean_backend.key"

(* Lean rejects a source file that is outside its root directory once symbolic
   links are resolved, as the links of a sandbox are. The rules that run Lean
   therefore require a sandbox of copies or hard links. *)
let real_files = "(sandbox preserve_file_kind)"

(* The Lean library against which [m] is compiled in [variant], from the
   directory of the variant. *)
let library_of variant m =
  source variant (if imports_all m then import_all_library else variant.library)

(* The file that changes when a library does. The rules that use a library
   depend on this file and not on the directory: the sandbox of a rule would
   contain a link to each of the thousands of files of the library, and creating
   it can take longer than the compilation. ocamlopt_lean finds the library
   outside the sandbox. *)
let key library = library ^ ".key"

let compile variant m =
  let file = source variant (m.name ^ ".lean") in
  let library = library_of variant m in
  (* The output is otherwise written beside the source. *)
  let output =
    match variant.subdir with None -> [] | Some _ -> ["-o"; m.name ^ ".cmx"]
  in
  rule ~conditions:(conditions m)
    [ field "targets" (files_of [m.name] unit_extensions);
      field "deps"
        ([file; key library; backend variant; real_files]
        @ files_of (imports m) unit_extensions);
      run_action
        (["ocamlopt_lean"; variant.flags; "-lean-library"; library; "-c"]
        @ output @ [file]) ]

(* The units of Lean's libraries that the modules [compiled] need, built once
   for a variant and compiled with its options. A module compiled against a
   library must find there every module of Lean's libraries that it imports. The
   library therefore contains Init, which every module imports, the modules that
   [compiled] import explicitly, and all the modules that these import. *)
let library ?conditions variant compiled =
  let imported =
    List.sort_uniq String.compare
      (List.concat_map (fun m -> m.library_imports) compiled)
  in
  rule ?conditions
    [ field "targets" ["(dir " ^ variant.library ^ ")"; key variant.library];
      field "deps"
        ["%{bin:ocamlopt_lean}"; "lean_backend.key"; "(sandbox always)"];
      run_action
        [ "sh";
          "%{dep:build_library.sh}";
          variant.library;
          String.concat "," ("Init" :: imported);
          variant.flags ] ]

(* The client of a module that defines [results], and the program that prints
   them under Lean. A module that defines [main] is itself the program: the
   driver generates the entry point when the last unit of a program is a Lean
   module that defines [main]. *)
let client m =
  match m.kind with Results -> [m.name ^ "_main.ml"] | Main | Imported -> []

let write_file ?conditions file lines =
  rule ?conditions
    [ Printf.sprintf " (action\n  (with-stdout-to %s\n   (progn\n%s)))" file
        (String.concat "\n"
           (List.map
              (fun line -> Printf.sprintf "    (echo %S)" (line ^ "\n"))
              lines)) ]

let write_client m =
  List.iter
    (fun file ->
      write_file ~conditions:(conditions m) file
        [ "let () = Lean_program.start ()";
          Printf.sprintf "let () = List.iter print_endline %s.results" m.name ])
    (client m)

let link variant m =
  let units = with_imports m in
  let library = library_of variant m in
  let objects = files_of units [".cmx"] @ client m in
  rule ~conditions:(conditions m)
    [ field "targets"
        ((m.name ^ ".exe")
        :: files_of
             (List.map Filename.remove_extension (client m))
             [".cmi"; ".cmx"; ".o"]);
      field "deps"
        (key library :: backend variant :: real_files
         :: files_of units linked_extensions
        @ client m);
      run_action
        (["ocamlopt_lean"; variant.flags; "-lean-library"; library; "-o"]
        @ ((m.name ^ ".exe") :: objects)) ]

(* The rules of Lean's native backend are in the subdirectory native, where Lean
   writes the .olean file of a module. OxCaml writes another in the directory of
   the tests. *)
let translate ?conditions name ~file ~imports =
  rule ?conditions
    [ field "targets" [name ^ ".olean"; name ^ ".c"];
      field "deps" (file :: real_files :: files_of imports [".olean"]);
      Printf.sprintf " (action\n  (setenv LEAN_PATH .\n  %s))"
        (field "run"
           [ "%{env:LEAN=lean}";
             "--root=" ^ Filename.dirname file;
             "-o";
             name ^ ".olean";
             "-c";
             name ^ ".c";
             file ]) ]

let runner m =
  match m.kind with Results -> ["Run" ^ m.name] | Main | Imported -> []

let native m =
  in_subdir (Some "native") (fun () ->
      let conditions = conditions m in
      translate ~conditions m.name
        ~file:("../" ^ m.name ^ ".lean")
        ~imports:(imports m);
      List.iter
        (fun runner ->
          write_file ~conditions (runner ^ ".lean")
            [ "import " ^ m.name;
              "def main : IO Unit := do";
              "  for line in results do IO.println line" ];
          translate ~conditions runner ~file:(runner ^ ".lean")
            ~imports:(with_imports m))
        (runner m))

let native_program m =
  let c_files =
    List.map (fun name -> "native/" ^ name ^ ".c") (with_imports m @ runner m)
  in
  rule ~conditions:(conditions m)
    [ field "targets" [m.name ^ ".native"];
      field "deps" c_files;
      run_action
        (["%{env:LEANC=leanc}"; "-O3"; "-o"; m.name ^ ".native"] @ c_files) ]

let outputs prefix = files_of [prefix] [".status"; ".stdout"; ".stderr"]

(* The systems for which a test can have an expected output of its own: the name
   that uname -s prints, which is the suffix of the file, and the system of the
   configuration of the compiler (ocamlopt -config), which is the variable
   %{system} of dune. *)
let systems = ["Darwin", "macosx"]

(* The expected outputs of the test [m] on [stream] that are for one system: the
   %{system} of each, and the file. *)
let expected_on_systems m stream =
  let prefix = m.name ^ stream ^ ".expected-" in
  List.filter_map
    (fun file ->
      if not (String.starts_with ~prefix file)
      then None
      else
        let start = String.length prefix in
        let name = String.sub file start (String.length file - start) in
        match List.assoc_opt name systems with
        | Some system -> Some (system, file)
        | None ->
          Printf.eprintf
            "gen_dune: %s: %s is not in the list [systems] of gen_dune.ml\n"
            file name;
          exit 2)
    files

(* The file with which the output of the OxCaml program of the test [m] on
   [stream] is compared on every system that has no expected output of its own:
   NAME.STREAM.expected if it exists, and otherwise the output of the program
   that Lean builds. *)
let wanted_elsewhere m stream =
  let expected = m.name ^ stream ^ ".expected" in
  if exists expected then expected else m.name ^ ".native" ^ stream

(* The file with which the output of the OxCaml program of the test [m] on
   [stream] is compared, in the directory of the tests. If the test has an
   expected output for one system, the file is NAME.STREAM.wanted, a copy of the
   file to compare with on the system of the build (see [select_wanted]). *)
let wanted m stream =
  match expected_on_systems m stream with
  | [] -> wanted_elsewhere m stream
  | _ :: _ -> m.name ^ stream ^ ".wanted"

(* The rules of NAME.STREAM.wanted. A script selects the expected output of a
   system by running uname -s. A dune action cannot do so, since the files that
   it reads are fixed before it runs. There is instead one rule for each system
   that has an expected output, and one for the other systems. Dune keeps the
   rule whose condition on %{system} holds when it reads the rules. *)
let select_wanted m =
  List.iter
    (fun stream ->
      let copy file =
        Printf.sprintf " (action\n  (copy %s %s))" file
          (m.name ^ stream ^ ".wanted")
      in
      match expected_on_systems m stream with
      | [] -> ()
      | on_systems ->
        List.iter
          (fun (system, file) ->
            rule
              ~conditions:
                (conditions m @ [Printf.sprintf "(= %%{system} %s)" system])
              [copy file])
          on_systems;
        rule
          ~conditions:
            (conditions m
            @ List.map
                (fun (system, _) -> Printf.sprintf "(<> %%{system} %s)" system)
                on_systems)
          [copy (wanted_elsewhere m stream)])
    [".stdout"; ".stderr"]

let source_of m =
  In_channel.with_open_text (m.name ^ ".lean") In_channel.input_all

(* Long programs that only start a task to have an idle worker. Their behaviour
   does not depend on scheduling. *)
let start_an_idle_worker = ["Manyaddresses"]

(* The programs whose behaviour depends on scheduling run one at a time (see
   scheduling.mli), under a lock that the runtime checks also take. *)
let one_at_a_time variant m =
  if
    Scheduling.matters (source_of m)
    && not (List.mem m.name start_an_idle_worker)
  then [field "locks" [source variant "test_program"]]
  else []

(* The files that a program of the test [m] reads when it runs from the
   directory of [variant], and the action that runs it. The program reads
   NAME.stdin and receives the arguments of NAME.args, if these files exist. The
   action writes [outputs prefix]. It fails unless each output is the same as
   the file that [wanted] gives for it, if any. [options] are other options of
   the command. [timeout] is the time limit of the run in seconds, as dune reads
   it from the environment. *)
let run ?(timeout = "%{env:LEAN_TEST_TIMEOUT=300}") ?(options = [])
    ?(wanted = []) variant m ~program ~prefix =
  let source = source variant in
  let input flag extension =
    if exists (m.name ^ extension)
    then [flag, source (m.name ^ extension)]
    else []
  in
  let inputs = input "-stdin" ".stdin" @ input "-args" ".args" in
  let rules = source "stderr.rules" in
  ( [program; rules; "(sandbox always)"]
    @ List.map snd inputs @ List.map snd wanted,
    field "run"
      (["%{exe:" ^ source "tools/lean_test.exe" ^ "}"; "run"]
      @ options @ ["-timeout"; timeout]
      @ List.concat_map (fun (flag, file) -> [flag; file]) (inputs @ wanted)
      @ ["-normalise"; rules; "-name"; m.name; "-o"; prefix; "./" ^ program]) )

(* How the program that Lean's native backend builds for [m] ends, and its
   output. The rule fails unless the program exits. *)
let reference variant m =
  let prefix = m.name ^ ".native" in
  let deps, action =
    run ~options:["-must-exit"] variant m ~program:prefix ~prefix
  in
  rule ~conditions:(conditions m)
    ([field "targets" (outputs prefix); field "deps" deps]
    @ one_at_a_time variant m
    @ [" (action\n " ^ action ^ ")"])

(* What each output of the OxCaml program of the test [m] must be, with the
   option of lean_test that compares the output with it. *)
let wanted_outputs variant m =
  List.map
    (fun stream ->
      ( "-" ^ String.sub stream 1 (String.length stream - 1),
        source variant (wanted m stream) ))
    [".status"; ".stdout"; ".stderr"]

(* The test of [m] in [variant]: the program that OxCaml builds must end as the
   reference does, with the same output. Its output is a target of the rule and
   not of a rule of its own, so that a test that has failed runs again at the
   next build. *)
let test variant m =
  let wanted = wanted_outputs variant m in
  let program = m.name ^ ".exe" in
  let deps, action =
    if List.mem m.name needs_release
    then
      let toolchain = "%{project_root}/lean/VERSION" in
      let deps, action = run variant m ~program ~prefix:m.name in
      let compare =
        field "run"
          [ "%{exe:" ^ source variant "tools/lean_test.exe" ^ "}";
            "if-release";
            toolchain;
            m.name;
            "sh";
            "-c";
            Printf.sprintf "\"%s\""
              (String.concat " && "
                 (List.map2
                    (fun (_, wanted) ours ->
                      Printf.sprintf "diff -u %s %s" wanted ours)
                    wanted (outputs m.name))) ]
      in
      ( deps @ List.map snd wanted @ [toolchain],
        Printf.sprintf " (progn\n  %s\n  %s)" action compare )
    else run ~wanted variant m ~program ~prefix:m.name
  in
  rule ~conditions:(conditions m)
    ([ " (alias runtest-lean)";
       field "targets" (outputs m.name);
       field "deps" deps ]
    @ one_at_a_time variant m
    @ [" (action\n " ^ action ^ ")"])

let is_test m = match m.kind with Results | Main -> true | Imported -> false

(* The library of the tests that import all of Lean, and the line that reports
   each of them as skipped where its rules do not exist. *)
let import_all_tests () =
  match List.filter (fun m -> is_test m && imports_all m) modules with
  | [] -> ()
  | tests ->
    print_string "; The Lean library of the tests that import all of Lean\n\n";
    library ~conditions:[import_all_is_set]
      { (List.hd variants) with library = import_all_library }
      tests;
    List.iter
      (fun m ->
        rule ~conditions:[import_all_is_not_set]
          [ " (alias runtest-lean)";
            Printf.sprintf " (action\n  (echo %S))"
              (Printf.sprintf
                 "SKIP %s: it compiles most of Lean's library, which takes \
                  about an hour; set LEAN_TEST_IMPORT_ALL to run it\n"
                 m.name) ])
      tests

(* The tests whose programs also run under stress: those whose behaviour depends
   on scheduling, those whose source mentions one of these names, and the tests
   of shared arrays. The behaviour of the latter depends on the garbage
   collector. *)
let sources_that_depend_on_collections =
  Str.regexp
    (String.concat "\\|"
       ["ptrAddr"; "ptrEq"; "ShareCommon"; "Runtime\\."; "used again after"])

(* A test that is compared with Lean only if Lean is a given release has no
   stress runs. *)
let is_stressed m =
  is_test m
  && (not (List.mem m.name needs_release))
  &&
  let source = source_of m in
  Scheduling.matters source
  ||
  match Str.search_forward sources_that_depend_on_collections source 0 with
  | (_ : int) -> true
  | exception Not_found -> false

(* The settings of the OxCaml runtime for the stress runs: values of
   OCAMLRUNPARAM, each with a name, which is part of the names of the outputs of
   its runs. They make collections far more frequent than usual.

   s is the size of the minor heap in words. With a small minor heap, minor
   collections are very frequent and surviving objects are moved early. (If s is
   not given, the Lean runtime chooses a large minor heap.) O is the space
   overhead above which the major heap is compacted at the end of a major
   collection, which moves objects again. The heap is compacted only when it has
   several chunks. Xpool_min_chunk_size is the minimum size of a chunk in bytes.

   Adding o=1, the space overhead targeted by the major collector, makes major
   collections, and hence compactions, very frequent. The programs then run
   several times more slowly, so the settings do not include it.

   With Xmain_stack_size above Xfiber_stack_size (both in words), the tasks of
   the pool run on the stacks of their domains and not in fibers, as in a
   program whose main stack is larger than the default. *)
let stress_settings =
  [ "small_minor_heap", "s=512";
    "compacting", "s=4k,O=0,Xpool_min_chunk_size=262144";
    "domain_stacks", "s=512,Xmain_stack_size=2M,Xfiber_stack_size=1M" ]

(* The stress runs that take minutes, by test and setting. They are under the
   alias runtest-lean-slow, and not under runtest-lean. With domain_stacks, each
   task that waits occupies a domain. These programs have dozens of tasks that
   wait, or thousands. A collection that involves so many domains is slow, and
   the runtime waits ten times as long before it runs another one to find the
   promises that have been dropped (see lean_collect.mli). *)
let slow_stress =
  [ "Lockqueues", "domain_stacks";
    "Locks", "domain_stacks";
    "Taskwait", "domain_stacks" ]

let is_slow_stress m setting =
  List.exists
    (fun (name, slow_setting) ->
      String.equal name m.name && String.equal slow_setting setting)
    slow_stress

(* How many times each program runs with each setting. *)
let stress_runs = 3

(* The time limit of a stress run, in seconds. Every minor collection stops all
   the domains. With a small minor heap, a program that starts tasks on every
   processor therefore runs many times more slowly, and more slowly still while
   other programs occupy the processors. Runs that take a few seconds with the
   default settings have taken more than 300 s on a loaded machine. The limit is
   therefore larger than that of the tests, and has a variable of its own. *)
let stress_timeout = "%{env:LEAN_STRESS_TIMEOUT=1200}"

(* The stress runs of [m] with one setting. The program that [test] checks with
   the default settings runs again, [stress_runs] times. Each run must end as
   [test] requires, with the same output. A run that is killed by a signal or
   times out therefore fails, regardless of its output. The rule depends on an
   output of [test], so that the stress runs of a program follow its test. It
   has no target: the outputs of the runs stay in the sandbox. *)
let stress variant m (setting, ocamlrunparam) =
  let deps, action =
    run ~timeout:stress_timeout
      ~options:["-runs"; string_of_int stress_runs]
      ~wanted:(wanted_outputs variant m) variant m ~program:(m.name ^ ".exe")
      ~prefix:(m.name ^ "." ^ setting)
  in
  let alias =
    if is_slow_stress m setting then "runtest-lean-slow" else "runtest-lean"
  in
  rule ~conditions:(conditions m)
    ([field "alias" [alias]; field "deps" (deps @ [m.name ^ ".status"])]
    @ one_at_a_time variant m
    @ [ Printf.sprintf " (action\n  (setenv OCAMLRUNPARAM %s\n  %s))"
          ocamlrunparam action ])

let () =
  print_string
    "; Generated by tools/gen_dune.exe, which describes the rules. To update \
     this\n\
     ; file after adding a test or changing what a test imports, run\n\
     ;   dune build @runtest-lean-rules --auto-promote\n\n";
  List.iter
    (fun m ->
      Printf.printf "; %s: Lean's native backend\n\n" m.name;
      native m;
      if is_test m
      then (
        native_program m;
        reference (List.hd variants) m;
        select_wanted m))
    modules;
  List.iter
    (fun variant ->
      let tests =
        List.filter
          (fun m ->
            is_test m
            &&
            match variant.tests with
            | None -> true
            | Some tests -> List.mem m.name tests)
          modules
      in
      (* The tests, and the modules that they import. *)
      let compiled =
        List.filter
          (fun m ->
            List.exists (fun test -> List.mem m.name (with_imports test)) tests)
          modules
      in
      Printf.printf "; The Lean library of the modules compiled with %s\n\n"
        variant.flags;
      library variant (List.filter (fun m -> not (imports_all m)) compiled);
      in_subdir variant.subdir (fun () ->
          List.iter
            (fun m ->
              Printf.printf "; %s: OxCaml, with %s\n\n" m.name variant.flags;
              compile variant m;
              if List.memq m tests
              then (
                write_client m;
                link variant m;
                test variant m))
            compiled))
    variants;
  import_all_tests ();
  List.iter
    (fun m ->
      if is_stressed m
      then
        List.iter
          (fun setting ->
            Printf.printf "; %s: the stress runs with the setting %s\n\n" m.name
              (fst setting);
            stress (List.hd variants) m setting)
          stress_settings)
    modules

(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Sebastien Hinderer, projet Gallium, INRIA Paris            *)
(*                                                                        *)
(*   Copyright 2016 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Main program of the ocamltest test driver *)

open Ocamltest_stdlib
open Tsl_ast
open Tsl_semantics

type behavior =
  | Skip_all
  | Run

(* this primitive announce should be used for tests
   that were aborted on system error before ocamltest
   could parse them *)
let announce_test_error test_filename error =
  Printf.printf " ... testing '%s' => unexpected error (%s)\n%!"
    (Filename.basename test_filename) error

let print_exn loc e bt =
  let open Printf in
  let locstring =
    if loc = Location.none then "" else begin
      let file = loc.Location.loc_start.Lexing.pos_fname in
      let line = loc.Location.loc_start.Lexing.pos_lnum in
      sprintf "%s:%d: " file line
    end
  in
  let msg =
    match e with
    | Variables.Variable_already_registered v ->
      sprintf "Variable \"%s\" is already in the environment.\n" v
    | Variables.No_such_variable v ->
      sprintf "Variable \"%s\" is not in the environment.\n" v
    | Environments.Modifiers_name_not_found name ->
      sprintf "Environment modifier \"%s\" does not exist.\n" name
    | Tsl_semantics.No_such_test_or_action name ->
      sprintf "This is not the name of a test or an action: \"%s\".\n" name
    | Ocaml_actions.Cannot_compile_file_type t ->
      sprintf "Cannot compile files of type %s.\n" t
    | Ocaml_flags.Invalid_codegen_variant message ->
      sprintf "%s.\n" message
    | _ ->
      sprintf "Unexpected exception: %s\n%s" (Printexc.to_string e) bt
  in
  eprintf "\n%s%s%!" locstring msg

exception Syntax_error of Lexing.position

let tsl_parse_file test_filename =
  let input_channel = open_in test_filename in
  let lexbuf = Lexing.from_channel input_channel in
  Location.init lexbuf test_filename;
  match Tsl_parser.tsl_script Tsl_lexer.token lexbuf with
    | exception Parsing.Parse_error ->
      raise (Syntax_error lexbuf.Lexing.lex_start_p)
    | exception e -> close_in input_channel; raise e
    | _ as tsl_block -> close_in input_channel; tsl_block

let tsl_parse_file_safe test_filename =
  try tsl_parse_file test_filename with
  | Sys_error message ->
    Printf.eprintf "%s\n%!" message;
    announce_test_error test_filename message;
    exit 1
  | Syntax_error p ->
    let open Lexing in
    Printf.eprintf "%s:%d.%d: syntax error in test script\n%!"
      test_filename p.pos_lnum (p.pos_cnum - p.pos_bol);
    announce_test_error test_filename "could not read test script";
    exit 1

let print_usage () =
  Printf.printf "%s\n%!" Options.usage

let report_error loc e bt =
  print_exn loc e bt;
  "=> error in test script"

type summary = Pass | Skip | Fail

let summary_of_result (r : Result.t) : summary =
  match r.status with
  | Pass | Predicate true -> Pass
  | Skip | Predicate false -> Skip
  | Fail -> Fail

let string_of_test_location ~branches line =
  String.concat ""
    (List.rev_map (fun branch -> Printf.sprintf "branch %d: " branch)
       branches)
  ^ Printf.sprintf "line %d" line

let run_test_tree log add_msg behavior env ast =
  (* Interpret the statements contained in [stmts] and [segments] (effectively,
     run [stmts @ List.concat segments]), then go into each of the subtrees in
     [subs]. [branches] is a list of indices of [split] arms that we've
     descended into. *)
  let rec run_statements behavior env stmts segments subs ~branches =
    match stmts with
    | Environment_statement s :: rest ->
      begin match interpret_environment_statement env s with
      | env ->
        run_statements behavior env rest segments subs ~branches
      | exception e ->
        let bt = Printexc.get_backtrace () in
        let line = s.loc.Location.loc_start.Lexing.pos_lnum in
        Printf.ksprintf
          (fun msg ->
            add_msg msg;
            Actions.Static (Result.fail_with_reason msg))
          "%s %s"
          (string_of_test_location ~branches line)
          (report_error s.loc e bt)
      end
    | Test (_, name, mods) :: rest ->
      let skip_all =
        match behavior with
        | Skip_all -> true
        | Run -> false
      in
      let locstr =
        if name.loc = Location.none then
          "default"
        else
          string_of_test_location ~branches
            name.loc.Location.loc_start.Lexing.pos_lnum
      in
      let name = { name with node = Environments.expand env name.node } in
      let test = lookup_test name in
      let (tasks, env) =
        match behavior with
        | Skip_all -> (Actions.Static Result.skip, env)
        | Run ->
          begin try
            let testenv =
              Ocaml_flags.with_variant_stdlib
                (List.fold_left apply_modifiers env mods)
            in
            Printf.fprintf log "Running test %s with %d actions\n%!"
              test.test_name
              (List.length test.test_actions);
            Tests.collect log testenv test
          with e ->
            if not skip_all then
              Printf.ksprintf add_msg "%s (%s) %s" locstr name.node
                (report_error name.loc e (Printexc.get_backtrace ()));
            (Actions.Static Result.fail, env)
          end
      in
      Actions.seq [tasks;
                   run_statements behavior env rest segments subs ~branches]
    | Split alternatives :: rest ->
      let count = List.length alternatives in
      let run_alternative i alternative =
        Printf.fprintf log "Running split branch %d of %d\n%!" (i + 1) count;
        run_statements behavior env alternative (rest :: segments)
          subs ~branches:(i + 1 :: branches)
      in
      Actions.par (List.mapi run_alternative alternatives)
    | [] ->
      run_segments behavior env segments subs ~branches
  and run_segments behavior env segments subs ~branches =
    match segments with
    | segment :: segments ->
        run_statements behavior env segment segments subs ~branches
    | [] ->
        (* If [subs] is empty, there are no further test actions to
           perform: we are at the end of a test path and can report
           our current summary. Otherwise we continue with each
           branch, and parallel-join the result summaries. *)
        begin match subs with
        | [] -> Actions.Static Result.pass
        | _ ->
        (* CR mshinwell/xclerc: maybe sequences of actions that "do something"
           and then have further actions that do not "do something" should be
           flagged *)
            Actions.par
              (List.map
                (run_tree behavior env ~branches)
                subs)
        end
  and run_tree behavior env (Ast (stmts, subs)) ~branches =
    run_statements behavior env stmts [] subs ~branches
  in
  match run_tree behavior env ast ~branches:[] with
  | Static r when Result.is_pass r ->
     add_msg "does the test tree do something? => failed";
     Actions.Static Result.fail
  | (Static _ | Task _) as t -> t

let get_test_source_directory test_dirname =
  if (Filename.is_relative test_dirname) then
    Sys.with_chdir test_dirname Sys.getcwd
  else test_dirname

let get_test_build_directory_prefix test_dirname =
  let ocamltestdir_variable = "OCAMLTESTDIR" in
  let root =
    Sys.getenv_with_default_value ocamltestdir_variable
      (Filename.concat (Sys.getcwd ()) "_ocamltest")
  in
  if test_dirname = "." then root
  else Filename.concat root test_dirname

let tests_to_skip = ref []

let init_tests_to_skip () =
  tests_to_skip := String.words (Sys.safe_getenv "OCAMLTEST_SKIP_TESTS")

let extract_rootenv (Ast (stmts, subs)) =
  let (env, stmts) = split_env stmts in
  (env, Ast (stmts, subs))

let test_file test_filename =
  let skip_test = List.mem test_filename !tests_to_skip in
  let tsl_ast = tsl_parse_file_safe test_filename in
  let (rootenv_statements, tsl_ast) = extract_rootenv tsl_ast in
  let tsl_ast = match[@ocaml.warning "-fragile-match"] tsl_ast with
    | Ast ([], []) ->
      let default_tests = Tests.default_tests() in
      let make_tree test =
        let id = make_identifier test.Tests.test_name in
        Ast ([Test (0, id, [])], [])
      in
      Ast ([], List.map make_tree default_tests)
    | _ -> tsl_ast
  in
  let used_tests = tests_in_tree tsl_ast in
  let used_actions = actions_in_tests used_tests in
  let action_names =
    let f act names = String.Set.add (Actions.name act) names in
    Actions.ActionSet.fold f used_actions String.Set.empty in
  let test_dirname = Filename.dirname test_filename in
  let test_basename = Filename.basename test_filename in
  let test_prefix = Filename.chop_extension test_basename in
  let test_directory =
    if test_dirname="." then test_prefix
    else Filename.concat test_dirname test_prefix in
  let test_source_directory = get_test_source_directory test_dirname in
  let hookname_prefix = Filename.concat test_source_directory test_prefix in
  let test_build_directory_prefix =
    get_test_build_directory_prefix test_directory in
  let log = if Options.log_to_stderr then stderr else open_out Filename.null in
  let rootenv, msgs, task =
       let promote = string_of_bool Options.promote in
       let default_timeout = string_of_int Options.default_timeout in
       let install_hook name =
         let hook_name = Filename.make_filename hookname_prefix name in
         if Sys.file_exists hook_name then begin
           let hook =
             Ocaml_flags.run_for_variant
               (fun ~command_env ->
                 Actions_helpers.run_hook ~command_env hook_name)
           in
           Actions.set_hook name hook
         end in
       String.Set.iter install_hook action_names;

       let reference_filename = Filename.concat
           test_source_directory (test_prefix ^ ".reference") in
       let make = try Sys.getenv "MAKE" with Not_found -> "make" in
       let initial_environment = Environments.from_bindings
           [
             Builtin_variables.dev_null, "/dev/null";
             Builtin_variables.make, make;
             Builtin_variables.test_file, test_basename;
             Builtin_variables.reference, reference_filename;
             Builtin_variables.test_source_directory, test_source_directory;
             Builtin_variables.test_build_directory_prefix,
               test_build_directory_prefix;
             Builtin_variables.promote, promote;
             Builtin_variables.timeout, default_timeout;
           ] in
       let initial_status = if skip_test then Skip_all else Run in
       let rootenv =
         Environments.initialize Environments.Pre log initial_environment
       in
       let msgs = ref [] in
       let add_msg s = msgs := s :: !msgs in
       let rootenv, initial_status, initial_summary =
         let rec loop env stmts =
           match stmts with
           | [] -> (env, initial_status, Actions.Static Result.pass)
           | s :: t ->
             begin match interpret_environment_statement env s with
             | env -> loop env t
             | exception e ->
               let bt = Printexc.get_backtrace () in
               let line = s.loc.Location.loc_start.Lexing.pos_lnum in
               Printf.ksprintf add_msg "line %d %s" line
                 (report_error s.loc e bt);
               (env, Skip_all, Actions.Static Result.fail)
             end
         in
         loop rootenv rootenv_statements
       in
       let rootenv = Environments.initialize Environments.Post log rootenv in
       rootenv,
       List.rev !msgs,
       Actions.seq [initial_summary;
                    run_test_tree log add_msg initial_status rootenv tsl_ast]
  in
  Actions.clear_all_hooks();
  if not Options.log_to_stderr then close_out log;
  rootenv, msgs, task

let run_test ~rootenv ~msgs ~task =
  let start = if Options.show_timings then Unix.gettimeofday () else 0.0 in
  let test_build_directory_prefix = Environments.safe_lookup
    Builtin_variables.test_build_directory_prefix rootenv
  in
  let test_basename = Environments.safe_lookup
    Builtin_variables.test_file rootenv
  in
  let test_prefix = Filename.chop_extension test_basename in
  let clean_test_build_directory () =
    try
      Sys.rm_rf test_build_directory_prefix
    with Sys_error _ -> ()
  in
  clean_test_build_directory ();
  Sys.make_directory test_build_directory_prefix;
  let log_filename =
    Filename.concat test_build_directory_prefix (test_prefix ^ ".log") in
  let log = if Options.log_to_stderr then stderr else open_out log_filename in
  let summary = Sys.with_chdir test_build_directory_prefix
    (fun () ->
       let result = Actions_eval.run_task ~log task in
       let common_prefix = " ... testing '" ^ test_basename ^ "'" in
       if Result.is_skip result && msgs <> [] then
         List.iter (Printf.printf "%s with %s\n%!" common_prefix) msgs
       else begin
         Printf.printf "%s %s%s\n%!" common_prefix
           (Result.string_of_result result)
           (if Options.show_timings && Result.is_pass result then
              let wall_clock_duration = Unix.gettimeofday () -. start in
              Printf.sprintf " (wall clock: %.02fs)" wall_clock_duration
            else "");
         if Result.is_fail result then
           List.iter (Printf.printf "%s with %s\n%!" common_prefix) msgs
       end;
       summary_of_result result
    ) in
  if not Options.log_to_stderr then close_out log;
  begin match summary with
  | Fail ->
      if not Options.log_to_stderr then
        Sys.dump_file stderr ~prefix:"> " log_filename
  | Pass | Skip ->
      if not Options.keep_test_dir_on_success then
        clean_test_build_directory ()
  end;
  summary

let is_test filename =
  let input_channel = open_in filename in
  let lexbuf = Lexing.from_channel input_channel in
  Fun.protect ~finally:(fun () -> close_in input_channel) begin fun () ->
    Tsl_lexer.is_test lexbuf
  end

let ignored s =
  s = "" || s.[0] = '_' || s.[0] = '.' || Filename.check_suffix s ".reference"

let sort_strings = List.sort String.compare

(* Directories whose [copy_files <dir>/*] stanza would match nothing must be
   skipped: dune errors out on globs that match no files. Dune globs do not
   match names starting with '.', and [copy_files] only copies files. *)
let has_copyable_files dir =
  Array.exists
    (fun s ->
      s <> "" && s.[0] <> '.' && not (Sys.is_directory (dir ^ "/" ^ s)))
    (Sys.readdir dir)

let find_test_dirs dir =
  let res = ref [] in
  let rec loop dir =
    let subdirs = ref [] in
    let contains_tests = ref false in
    Array.iter (fun s ->
        if ignored s then ()
        else begin
          let s = dir ^ "/" ^ s in
          if Sys.is_directory s then begin
            let subdir_has_tests = loop s in
            if not subdir_has_tests && has_copyable_files s then
              subdirs := s :: !subdirs;
          end else if not !contains_tests && is_test s then
            contains_tests := true
        end
      ) (Sys.readdir dir);
    if !contains_tests then res := (dir, sort_strings !subdirs) :: !res;
    !contains_tests
  in
  loop dir |> ignore;
  List.sort (fun (a,_) (b,_) -> String.compare a b) !res

let list_tests dir =
  let res = ref [] in
  if Sys.is_directory dir then begin
    Array.iter (fun s ->
        if ignored s then ()
        else begin
          let s' = dir ^ "/" ^ s in
          if Sys.is_directory s' || not (is_test s') then ()
          else res := s :: !res
        end
      ) (Sys.readdir dir)
  end;
  sort_strings !res

let find_tests dir =
  if Sys.is_directory dir then
    List.concat_map
      (fun (test_dir,_) ->
         List.map (Filename.concat test_dir) (list_tests test_dir))
      (find_test_dirs dir)
  else if is_test dir then [dir]
  else []

let () =
  Actions.init ();
  Builtin_actions.init ();
  Builtin_variables.init ();
  Ocaml_actions.init ();
  Ocaml_modifiers.init ();
  Ocaml_tests.init ();
  Ocaml_variables.init ();
  Debugger_actions.init ();
  Debugger_variables.init ();
  Strace.init ();
  init_tests_to_skip()

(* The native hosts that the test tree has for the base variant and
   lacks for the suite variant. *)
let missing_native_hosts () =
  match Ocaml_flags.suite_codegen_variant with
  | None -> []
  | Some _ as variant ->
    List.filter_map
      (fun host ->
        let program = Ocaml_files.native_host ~variant host in
        if Sys.file_exists (Ocaml_files.native_host ~variant:None host)
           && not (Sys.file_exists program)
        then Some program
        else None)
      Ocaml_files.[Expectnat; Ocamlnat; Codegen]

(* A suite variant that this install or this test tree cannot serve would
   turn the whole run into failures, so it is refused before anything
   runs. *)
let check_suite_codegen_variant () =
  let name = Options.codegen_variant in
  let available () =
    Printf.sprintf "(available: %s)"
      (String.concat " " (Ocaml_flags.available_codegen_variants ()))
  in
  let problem =
    if String.equal name "" then None
    else if Option.is_none (Codegen_variant_name.of_string name)
    then Some ("is not the name of a codegen variant " ^ available ())
    else if not (Ocaml_flags.codegen_variant_available name)
    then Some ("is not built in the install under test " ^ available ())
    else
      match missing_native_hosts () with
      | [] -> None
      | program :: _ ->
        Some
          (Printf.sprintf
             "has no native test hosts in this test tree (%s does not exist)"
             program)
  in
  match problem with
  | None -> ()
  | Some problem ->
    Printf.eprintf "ocamltest: -codegen-variant: '%s' %s\n%!" name problem;
    exit 2

let check_inherited_axis_settings () =
  match Ocaml_flags.inherited_axis_settings with
  | [] -> ()
  | settings ->
    Printf.eprintf
      "ocamltest: OCAMLPARAM=%s in the environment has a setting for an \
       axis of the codegen variant (%s). ocamltest selects the variant of \
       every test itself: take the setting out, and to run the tests under \
       a variant give -codegen-variant <name> (CODEGEN_VARIANT=<name> to \
       the make targets).\n%!"
      Ocaml_flags.inherited_ocamlparam
      (String.concat ", " settings);
    exit 2

let () =
  check_inherited_axis_settings ();
  Ocaml_flags.take_off_inherited_variant_prefix ();
  check_suite_codegen_variant ();
  let failed = ref false in
  let work_done = ref false in
  let list_all_tests dir =
    find_test_dirs dir |> List.iter (fun (dir,_) ->
      list_tests dir |> List.iter (fun test ->
        print_endline (Filename.concat dir test)))
  in
  let list_tests dir =
    match list_tests dir with
    | [] -> failed := true
    | res ->
       if Options.dune then begin
         if dir <> Filename.current_dir_name then begin
           Sys.chdir dir;
         end;
         let gen_file f =
           let env, _msgs, task = test_file f in
           match task with
           | Actions.Static r ->
              Format.printf ";; %s %S@." f (Result.string_of_result r)
           | Actions.Task task ->
              Actions_eval.print_task_dune_file ~dir env task
         in
         List.iter gen_file res
       end else List.iter print_endline res
  in
  let find_test_dirs dir =
    let print_dune (test_dir, subdirs) =
      let open Sexp in
      let rec invert = function
        | s when s = "" || s = Filename.current_dir_name ->
           Filename.current_dir_name
        | s when Filename.dirname s = Filename.current_dir_name ->
           Filename.parent_dir_name
        | s ->
           Filename.(concat (invert (dirname s)) parent_dir_name)
      in
      let inv = invert test_dir ^ Filename.dir_sep in
      let test_suff =
        match String.remove_prefix ~prefix:"tests/" test_dir with
        | Some suff -> suff
        | None -> failwith "Dune rule generation only supported for tests/<DIR>"
      in
      let run_dir = "run/" ^ test_suff in
      let gen_dir = "gen/" ^ test_suff in
      let cmd =
        [A "%{project_root}/ocamltest/ocamltest.native";
         A "-no-ocamlsrcdir";
         A "-dune";
         A "-list-tests";
         A (inv ^ test_dir)]
      in
      let rules =
        S [A "subdir"; A gen_dir;
           S [A "rule";
              S [A "target"; A "rules.dune"];
              S [A "enabled_if"; S [A "="; A "%{context_name}"; A "default"]];
              S [A "deps"; S [A "source_tree"; A (inv ^ test_dir)]];
              S [A "action";
                 S [A "with-stdout-to"; A "%{target}";
                    S (A "run" :: cmd)]]];
           S [A "rule";
              S [A "target"; A "rules.dune"];
              S [A "enabled_if"; S [A "<>"; A "%{context_name}"; A "default"]];
              S [A "action"; S [A "write-file"; A "%{target}"; A ""]]]]
      in
      let subdir_copies =
        subdirs |> List.map (fun dir ->
          let inv = invert dir ^ Filename.dir_sep in
          let dirname =
            Option.get (String.remove_prefix ~prefix:(test_dir ^ "/") dir) in
          S [A "subdir"; A dirname;
             S [A "copy_files"; S [A "only_sources"; A "true"];
                 S [A "files"; A (inv ^ test_dir ^ "/" ^ dirname ^ "/*")]]])
      in
      let run =
        S ([A "subdir"; A run_dir;
            S [A "copy_files"; S [A "only_sources"; A "true"];
               S [A "files"; A (inv ^ test_dir ^ "/*")]];
            S [A "dynamic_include"; A (inv ^ gen_dir ^ "/rules.dune")]] @
            subdir_copies)
      in
      Format.printf "%a@.%a@.@." pp rules pp run
    in
    let dirs = find_test_dirs dir in
    if Options.dune then List.iter print_dune dirs
    else List.iter (fun (d,_) -> print_endline d) dirs
  in
  let find_tests dir = List.iter print_endline (find_tests dir) in
  let doit f x = work_done := true; f x in
  List.iter (doit find_test_dirs) Options.find_test_dirs;
  List.iter (doit list_tests) Options.list_tests;
  List.iter (doit find_tests) Options.find_tests;
  List.iter (doit list_all_tests) Options.list_all_tests;
  let do_file f =
    if Options.translate then
      Translate.file ~style:Options.style ~compact:Options.compact f
    else if Options.dune then
      failwith "-dune supported only when listing tests"
    else
      let rootenv, msgs, task = test_file f in
      if Options.shell then
        Actions_eval.print_task_commands rootenv task
      else
        let summary = run_test ~rootenv ~msgs ~task in
        match summary with
        | Pass | Skip -> ()
        | Fail ->
           if not Options.exit_0_on_failure then failed := true
  in
  List.iter (doit do_file) Options.files_to_test;
  if not !work_done then print_usage();
  if !failed || not !work_done then exit 1

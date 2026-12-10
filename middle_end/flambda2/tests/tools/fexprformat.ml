open Import

let read_file filename = In_channel.with_open_bin filename In_channel.input_all

let write_file filename contents =
  Out_channel.with_open_bin filename (fun oc ->
      Out_channel.output_string oc contents)

let print_unit unit =
  let fexpr = Flambda_to_fexpr.conv unit in
  Flambda2_ui.Flambda_colours.without_colours ~f:(fun () ->
      Format.asprintf "%a" Print_fexpr.flambda_unit fexpr)

let parse_file file =
  let unit_info = Parse_flambda.make_unit_info ~filename:file in
  (* Need to get this right or the conversion will complain about binding
     non-local symbols *)
  Env.set_current_unit unit_info;
  Parse_flambda.parse file

let format_fexpr_file file =
  match parse_file file with
  | Ok unit -> print_unit unit
  | Error e ->
    Test_utils.dump_error e;
    prerr_string (read_file file);
    raise Test_utils.Failure

let format_fexpr_string ~context text =
  let tmp = Filename.temp_file "fexprformat" ".fl" in
  Misc.try_finally
    ~always:(fun () -> Misc.remove_file tmp)
    (fun () ->
      write_file tmp text;
      match parse_file tmp with
      | Ok unit -> Some (print_unit unit)
      | Error e ->
        Printf.eprintf "%s: skipping block that does not parse:\n%!" context;
        Test_utils.dump_error e;
        None)

let format_expect_file file =
  Expectcommon.map_expectations file ~f:(fun kind filters str ->
      match kind, filters with
      | Expect_fexpr, [_] -> (
        let text =
          if String.starts_with ~prefix:"\n" str
          then String.sub str 1 (String.length str - 1)
          else str
        in
        match format_fexpr_string ~context:file text with
        | Some text -> "\n" ^ text
        | None -> str)
      | (Expect_toplevel | Expect_asm _ | Expect_fexpr), _ -> str)

let format_file file =
  if Filename.check_suffix file ".ml"
  then format_expect_file file
  else format_fexpr_file file

let usage_msg = "fexprformat [-i | --inplace | --check] <file1> [<file2>] ..."

let input_files = ref []

let in_place = ref false

let check = ref false

let anon_fun filename = input_files := filename :: !input_files

let speclist =
  [ "-i", Arg.Set in_place, "Format in-place, overwriting input file(s).";
    "--inplace", Arg.Set in_place, "Format in-place, overwriting input file(s).";
    ( "--check",
      Arg.Set check,
      "Check whether the input files already are formatted. Mutually exclusive \
       with --inplace.\n" ) ]

let () =
  Flambda2_ui.Flambda_features.set_machine_width Sixty_four;
  Clflags.canonical_ids := true;
  Arg.parse speclist anon_fun usage_msg;
  if !in_place && !check
  then (
    Printf.eprintf "fexprformat: Cannot specify --inplace with --check";
    exit 1);
  if ((not !in_place) && not !check) && List.length !input_files != 1
  then (
    Printf.eprintf
      "fexprformat: Must specify exactly one input file without --inplace or \
       --check";
    exit 1);
  let ok = ref true in
  List.iter
    (fun input_file ->
      match format_file input_file with
      | exception exn ->
        (match exn with
        | Test_utils.Failure | Misc.Fatal_error -> ()
        | _ -> Location.report_exception Format.err_formatter exn);
        Printf.eprintf "fexprformat: failed to format %s\n%!" input_file;
        ok := false
      | output_text ->
        if !in_place
        then (
          if not (String.equal (read_file input_file) output_text)
          then write_file input_file output_text)
        else if !check
        then (
          if not (String.equal (read_file input_file) output_text)
          then (
            Printf.eprintf "fexprformat: %s is not formatted\n%!" input_file;
            ok := false))
        else print_string output_text)
    (List.rev !input_files);
  if not !ok then exit 1

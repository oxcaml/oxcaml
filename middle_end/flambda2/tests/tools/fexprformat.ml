open Import

let save unit filename =
  let out = open_out filename in
  Misc.try_finally
    ~always:(fun () -> close_out out)
    ~exceptionally:(fun () -> Misc.remove_file filename)
    (fun () ->
      let ppf = out |> Format.formatter_of_out_channel in
      let fexpr = unit |> Flambda_to_fexpr.conv in
      Flambda2_ui.Flambda_colours.without_colours ~f:(fun () ->
          Print_fexpr.flambda_unit ppf fexpr);
      Format.pp_print_flush ppf ())

let dump_text filename =
  In_channel.with_open_text filename (fun in_ ->
      let rec loop () =
        match In_channel.input_line in_ with
        | Some line ->
          Printf.eprintf "%s\n" line;
          loop ()
        | None -> ()
      in
      loop ())

let fexprformat file =
  try
    let unit_info = Parse_flambda.make_unit_info ~filename:file in
    (* Need to get this right or the conversion will complain about binding
       non-local symbols *)
    Env.set_current_unit unit_info;
    match Parse_flambda.parse file with
    | Ok unit -> unit
    | Error e ->
      Test_utils.dump_error e;
      dump_text file;
      raise Test_utils.Failure
  with Test_utils.Failure -> exit 1

let usage_msg = "fexprformat [-i | --inplace] <file1> [<file2>] ..."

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
  List.iter
    (fun input_file ->
      let unit = fexprformat input_file in
      if !in_place
      then save unit input_file
      else if !check
      then (
        let input_text =
          let ic = open_in input_file in
          Misc.try_finally
            ~always:(fun () -> close_in ic)
            (fun () -> In_channel.input_all ic)
        in
        let output_text =
          let fexpr = Flambda_to_fexpr.conv unit in
          Flambda2_ui.Flambda_colours.without_colours ~f:(fun () ->
              Format.asprintf "%a" Print_fexpr.flambda_unit fexpr)
        in
        if not (String.equal input_text output_text) then exit 1)
      else
        let fexpr = Flambda_to_fexpr.conv unit in
        Flambda2_ui.Flambda_colours.without_colours ~f:(fun () ->
            Format.printf "%a" Print_fexpr.flambda_unit fexpr;
            Format.pp_print_flush Format.std_formatter ()))
    !input_files

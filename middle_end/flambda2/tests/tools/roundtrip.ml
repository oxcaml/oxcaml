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

let () =
  Flambda2_ui.Flambda_features.set_machine_width Sixty_four;
  try
    let file = Sys.argv.(1) in
    let unit_info = Parse_flambda.make_unit_info ~filename:file in
    (* Need to get this right or the conversion will complain about binding
       non-local symbols *)
    Env.set_current_unit unit_info;
    let unit =
      match Parse_flambda.parse file with
      | Ok unit -> unit
      | Error e ->
        Test_utils.dump_error e;
        dump_text file;
        raise Test_utils.Failure
    in
    (* CR Keryan: Changing filename kills function slot matching because of
       freshly generated computation unit name *)
    let temp_file =
      Filename.temp_file
        ("roundtrip_" ^ Filename.remove_extension (Filename.basename file))
        ".fl"
    in
    save unit temp_file;
    let unit' =
      Misc.try_finally
        ~always:(fun () -> Sys.remove temp_file)
        (fun () ->
          match Parse_flambda.parse temp_file with
          | Ok unit' -> unit'
          | Error e ->
            Test_utils.dump_error e;
            dump_text temp_file;
            Out_channel.flush stderr;
            raise Test_utils.Failure)
    in
    match Compare.flambda_units unit unit' with
    | Equivalent -> Printf.eprintf "Roundtrip test: %s: PASS\n" file
    | Different { approximant } ->
      let corrected_file = file ^ ".corrected" in
      Printf.eprintf "Roundtrip test: %s: FAIL\nSaving corrected file as %s\n"
        file corrected_file;
      (* For Dune, return 0 on failure with corrections *)
      save approximant corrected_file
  with Test_utils.Failure -> exit 1

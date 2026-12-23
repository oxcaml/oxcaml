(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Clflags

let usage = "Usage: ocamlopt <options> <files>\nOptions are:"

module Options = Oxcaml_args.Make_optcomp_options
        (Oxcaml_args.Default.Optmain)

let main unix argv ppf ~flambda2:(module Flambda2 : Optcomp_intf.Flambda2) =
  Clflags.set_target Clflags.Target.Native;
  (* Register mmap for FDO profiles so queries only fault in pages they touch.
     [Unix] is only available here. *)
  Fdo_profile.register_mmap (fun filename ->
      let module U = (val unix : Compiler_owee.Unix_intf.S) in
      let fd = U.openfile filename [U.O_RDONLY] 0 in
      Fun.protect
        ~finally:(fun () -> U.close fd)
        (fun () ->
          Bigarray.array1_of_genarray
            (U.map_file fd Bigarray.char Bigarray.c_layout false [| -1 |])));
  let columns =
    match Sys.getenv "COLUMNS" with
    | exception Not_found -> None
    | columns ->
      try Some (int_of_string columns)
      with _ -> None
  in
  (match columns with
  | None -> ()
  | Some columns ->
    (* Avoid getting too close to the edge just in case we've mismeasured
       the boxes for some reason. *)
    let columns = columns - 5 in
    let set_geometry ppf =
      Format.pp_set_margin ppf columns;
      (* Make sure the max indent is at least 3/4 of the total width. Without
         this, output can be unreadable no matter how wide your screen is. Note
         that [Format.pp_set_margin] already messes with the max indent
         sometimes, so we want to check [Format.pp_get_max_indent] rather than
         make assumptions. *)
      let desired_max_indent = columns * 3 / 4 in
      if Format.pp_get_max_indent ppf () < desired_max_indent then
        Format.pp_set_max_indent ppf desired_max_indent
    in
    set_geometry Format.std_formatter;
    set_geometry Format.err_formatter);
  match
    Compenv.warnings_for_discarded_params := true;
    Compenv.set_extra_params
      (Some Oxcaml_args.Extra_params.read_param);
    Clflags.Opt_flag_handler.set Oxcaml_flags.opt_flag_handler;
    Compenv.readenv ppf Before_args;
    Clflags.add_arguments __LOC__ (Arch.command_line_options @ Options.list);
    Clflags.add_arguments __LOC__
      ["-depend", Arg.Unit Makedepend.main_from_option,
       "<options> Compute dependencies \
        (use 'ocamlopt -depend -help' for details)"];
    Compenv.parse_arguments (ref argv) Compenv.anonymous "ocamlopt";
    Location.read_clflags_from_env ();
    (* Set platform-appropriate DWARF fission default when oxcaml-dwarf is
       enabled *)
    if Config.oxcaml_dwarf &&
       !Clflags.dwarf_fission = Clflags.Fission_none &&
       Target_system.is_macos () then
      Clflags.dwarf_fission := Clflags.Fission_dsymutil;
    (* Set up DWARF compression for C compiler invocations *)
    if !Clflags.debug && Clflags.target_is_native () then
      Clflags.dwarf_c_toolchain_flag :=
        Dwarf_flags.get_dwarf_c_toolchain_flag ();
    if !Oxcaml_flags.gc_timings then Gc_timings.start_collection ();
    if !Clflags.plugin then
      Compenv.fatal "-plugin is only supported up to OCaml 4.08.0";
    (* Only the amd64 emitter emits the metadata, in an ELF section. *)
    if !Oxcaml_flags.fdo_metadata then begin
      let elf =
        match Target_system.system () with
        | Linux | FreeBSD | NetBSD | OpenBSD | Generic_BSD | Solaris
        | Dragonfly | GNU | BeOS -> true
        | Windows _ | MacOS_like | Unknown -> false
      in
      if not (Target_system.architecture () = Target_system.X86_64 && elf)
      then
        Compenv.fatal "-fdo-metadata is only supported on amd64 ELF targets"
    end;
    List.iter (fun (flag, set) ->
        if set && Option.is_none !Oxcaml_flags.fdo_profile_path then
          Compenv.fatal (flag ^ " needs -fdo-profile"))
      [ "-dfdo", !Oxcaml_flags.dump_fdo;
        "-fdo-reorder-blocks", !Oxcaml_flags.fdo_reorder_blocks;
        "-fdo-reorder-functions", !Oxcaml_flags.fdo_reorder_functions ];
    (* Force loading the profile now so errors are reported before compiling. *)
    ignore (Oxcaml_flags.fdo_profile () : Fdo_profile.t option);
    if !Oxcaml_flags.fdo_reorder_functions then begin
      if String.equal Config.architecture "arm64" then
        Compenv.fatal "-fdo-reorder-functions is not supported on arm64";
      if !Oxcaml_flags.internal_assembler then
        Compenv.fatal
          "-fdo-reorder-functions is not supported with -internal-assembler";
      (* The linker reorders sections, so each function needs its own. *)
      if not Config.function_sections then
        Compenv.fatal "OCaml has been configured without support for \
                       -function-sections, which -fdo-reorder-functions needs";
      Clflags.function_sections := true
    end;
    if !Clflags.requires_metaprogramming
      && not Language_extension.(is_enabled Runtime_metaprogramming) then
        Compenv.fatal "The -requires-metaprogramming flag is only supported \
                       with the runtime metaprogramming extension";
    if !Clflags.uses_metaprogramming
      && not Language_extension.(is_enabled Runtime_metaprogramming) then
        Compenv.fatal "The -uses-metaprogramming flag is only supported \
                       with the runtime metaprogramming extension";
    let (module Compiler : Optcompile.S) =
      match Clflags.jsir_target () with
      | Some target ->
        let unsupported what =
          Compenv.fatal
            (Printf.sprintf "%s is not supported when targeting %s" what
               (Clflags.Jsir_target.program_name target))
        in
        if !output_c_object then unsupported "-output-obj";
        if !make_package then unsupported "-pack";
        let supported_effects = Clflags.Jsoo_effects.supported_by target in
        (match Clflags.jsoo_effects () with
         | Some effects when not (List.mem effects supported_effects) ->
           let supported_effects =
             List.map Clflags.Jsoo_effects.to_string supported_effects
             |> String.concat ", "
           in
           Compenv.fatal
             (Printf.sprintf
                "-jsoo-effects %s is not supported when targeting %s \
                 (supported values: %s)"
                (Clflags.Jsoo_effects.to_string effects)
                (Clflags.Jsir_target.program_name target)
                supported_effects)
         | Some _ | None -> ());
        Jscomp.make target ~link_jsir:!Clflags.link_jsir
          ~lambda_to_jsir:Flambda2.lambda_to_jsir
          ~jsir_linker:Flambda2.link_jsir
      | None -> Optcompile.native unix ~flambda2:Flambda2.lambda_to_cmm
    in
    begin try
      Compenv.process_deferred_actions
        (ppf,
         Compiler.implementation,
         Compiler.interface,
         Compiler.ext_flambda_obj,
         Compiler.ext_flambda_lib);
    with Arg.Bad msg ->
      begin
        prerr_endline msg;
        Clflags.print_arguments usage;
        exit 2
      end
    end;
    Compenv.readenv ppf Before_link;
    if
      List.length (List.filter (fun x -> !x)
                     [make_package; make_archive; shared; instantiate;
                      functorize;
                      Compenv.stop_early; output_c_object]) > 1
    then
    begin
      let module P = Clflags.Compiler_pass in
      match !stop_after with
      | None ->
          Compenv.fatal "Please specify at most one of -pack, -a, -shared, -c, \
                         -output-obj, -instantiate, -functorize";
      | Some ((P.Parsing | P.Typing | P.Transl | P.Lambda | P.Middle_end
              | P.Linearization
              | P.Simplify_cfg | P.Emit | P.Selection
              | P.Register_allocation | P.Llvmize) as p) ->
        assert (P.is_compilation_pass p);
        Compenv.fatalf
          "Options -i and -stop-after (%s) \
           are  incompatible with -pack, -a, -shared, -output-obj"
          (String.concat "|"
             (P.available_pass_names ~filter:(fun _ -> true) ~native:true))
    end;
    if !make_archive then begin
      Compmisc.init_path ();
      let target = Compenv.extract_output !output_name in
      Compiler.create_archive
        (Compenv.get_objfiles ~with_ocamlparam:false) target;
      Warnings.check_fatal ();
    end
    else if !make_package then begin
      Compmisc.init_path ();
      let target = Compenv.extract_output !output_name in
      Compmisc.with_ppf_dump ~file_prefix:target (fun ppf_dump ->
        Compiler.package_files ~ppf_dump (Compmisc.initial_env ())
          (Compenv.get_objfiles ~with_ocamlparam:false) target);
      Warnings.check_fatal ();
    end
    else if !instantiate then begin
      Compmisc.init_path ();
      (* Requiring [-o] isn't really necessary, but we don't intend for humans
         to be invoking [-instantiate] by hand, and computing the correct value
         here would be awkward *)
      let target = Compenv.extract_output !output_name in
      let src, args =
        match Compenv.get_objfiles ~with_ocamlparam:false with
        | [] | [_] ->
          Printf.ksprintf Compenv.fatal
            "Must specify a %s file and at least one argument unit name \
             with -instantiate"
            Compiler.ext_flambda_obj
        | src :: args ->
          src, args
      in
      Compiler.instantiate ~src ~args target;
      Warnings.check_fatal ();
    end
    else if !functorize then begin
      Compmisc.init_path ();
      let target = Compenv.extract_output !output_name in
      let input_module_names =
        Compenv.get_objfiles ~with_ocamlparam:false
        |> Functorizer.validate_inputs
      in
      Compiler.functorize input_module_names target;
      Warnings.check_fatal ();
    end
    else if !shared then begin
      Compmisc.init_path ();
      let target = Compenv.extract_output !output_name in
      Compmisc.with_ppf_dump ~file_prefix:target (fun ppf_dump ->
        Compiler.link_shared ~ppf_dump (Linkenv.create ())
          (Compenv.get_objfiles ~with_ocamlparam:false) target);
      Warnings.check_fatal ();
    end
    else if not !Compenv.stop_early && !objfiles <> [] then begin
      let target =
        if !output_c_object then
          let s = Compenv.extract_output !output_name in
          if (Filename.check_suffix s Config.ext_obj
            || Filename.check_suffix s Config.ext_dll)
          then s
          else
            Compenv.fatal
              (Printf.sprintf
                 "The extension of the output file must be %s or %s"
                 Config.ext_obj Config.ext_dll
              )
        else
          match !output_name with
          | Some name -> name
          | None -> Compiler.default_executable_name
      in
      Compmisc.init_path ();
      Compmisc.with_ppf_dump ~file_prefix:target (fun ppf_dump ->
          let objs = Compenv.get_objfiles ~with_ocamlparam:true in
          Compiler.link
            ~ppf_dump objs target);
      Warnings.check_fatal ();
    end;
  with
  | exception (Compenv.Exit_with_status n) ->
    n
  | exception x ->
    Location.report_exception ppf x;
    2
  | () ->
    if Clflags.profile_action_trace () then
      Profile.output_to_action_trace (Clflags.profile_columns ());
    let output_profile_csv ppf_file = Profile.output_to_csv
      ppf_file (Clflags.profile_columns ())
      ~timings_precision:!Clflags.timings_precision
    in
    let output_profile_standard ppf =
      if !Oxcaml_flags.gc_timings then begin
        let minor = Gc_timings.gc_minor_ns () in
        let major = Gc_timings.gc_major_ns () in
        let stats = Gc.quick_stat () in
        let secs x = x *. 1e-9 in
        let precision = !Clflags.timings_precision in
        let w2b n = n * (Sys.word_size / 8) in
        let fw2b x = w2b (Float.to_int x) in
        Format.fprintf ppf "%0.*fs gc\n" precision (secs (minor +. major));
        Format.fprintf ppf "  %0.*fs minor\n" precision (secs minor);
        Format.fprintf ppf "  %0.*fs major\n" precision (secs major);
        Format.fprintf ppf "- heap\n";
        (* Having minor + major + promoted = total alloc make more sense for
          hierarchical stats. *)
        Format.fprintf ppf "  %ib alloc\n"
          (fw2b stats.minor_words + (fw2b stats.major_words - fw2b stats.promoted_words));
        Format.fprintf ppf "    %ib minor\n"
          (fw2b stats.minor_words - fw2b stats.promoted_words);
        Format.fprintf ppf "    %ib major\n"
          (fw2b stats.major_words - fw2b stats.promoted_words);
        Format.fprintf ppf "    %ib promoted\n"
          (fw2b stats.promoted_words);
        Format.fprintf ppf "  %ib top\n" (w2b stats.top_heap_words);
        Format.fprintf ppf "  %i collections\n"
          (stats.minor_collections + stats.major_collections);
        Format.fprintf ppf "    %i minor\n" stats.minor_collections;
        Format.fprintf ppf "    %i major\n" stats.major_collections;
      end;
      if Clflags.print_profile () then
        Profile.print ppf (Clflags.profile_columns ())
          ~timings_precision:!Clflags.timings_precision
    in
    (if !Clflags.dump_into_csv then
      let file_prefix =
        Compmisc.get_profile_file_prefix
          ~expected_suffix:".csv" ~default_name:"profile"
      in
      Compmisc.with_ppf_file
        ~file_prefix ~file_extension:".csv" output_profile_csv
    else if !Oxcaml_flags.gc_timings || Clflags.print_profile () then
      let file_prefix =
        Compmisc.get_profile_file_prefix
          ~expected_suffix:".dump" ~default_name:"profile"
      in
      Compmisc.with_ppf_dump ~stdout:() ~file_prefix output_profile_standard);
    0

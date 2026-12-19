(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 2002 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** The batch compiler *)

open Misc
open Compile_common

module type S = sig
  include Optcomp_intf.File_extensions

  val interface : source_file:string -> output_prefix:string -> unit

  val implementation :
    start_from:Clflags.Compiler_pass.t ->
    source_file:string ->
    output_prefix:string ->
    keep_symbol_tables:bool ->
    unit

  val instance :
    source_file:string ->
    output_prefix:string ->
    compilation_unit:Compilation_unit.t ->
    runtime_args:Translmod.runtime_arg list ->
    main_module_block_repr:Lambda.module_representation ->
    keep_symbol_tables:bool ->
    unit

  val link : ppf_dump:Format.formatter -> string list -> string -> unit

  val link_shared :
    ppf_dump:Format.formatter -> Linkenv.t -> string list -> string -> unit

  val create_archive : string list -> string -> unit

  val instantiate : src:string -> args:string list -> string -> unit

  val functorize : Compilation_unit.Name.Set.t -> string -> unit

  val package_files :
    ppf_dump:Format.formatter -> Env.t -> string list -> string -> unit
end

module Make (Backend : Optcomp_intf.Backend) : S = struct
  let tool_name = "ocamlopt"

  include (Backend : Optcomp_intf.File_extensions)

  let with_info ~dump_ext =
    let dump_ext =
      if StringLabels.starts_with dump_ext ~prefix:"."
      then
        StringLabels.sub dump_ext ~pos:1 ~len:(StringLabels.length dump_ext - 1)
      else dump_ext
    in
    Compile_common.with_info ~backend:(Opt Backend.backend) ~tool_name ~dump_ext

  let interface ~source_file ~output_prefix =
    let unit_info =
      unit_info_from_cu_or_output_prefix ~source_file Intf ~output_prefix
        ~compilation_unit:Inferred_from_output_prefix
    in
    with_info ~dump_ext:"cmi" unit_info @@ fun info ->
    Compile_common.interface
      ~hook_parse_tree:(Compiler_hooks.execute Compiler_hooks.Parse_tree_intf)
      ~hook_typed_tree:(Compiler_hooks.execute Compiler_hooks.Typed_tree_intf)
      info

  (** Native compilation backend for .ml files. *)

  let compile_from_tlambda i tlambda ~keep_symbol_tables =
    tlambda
    |> Profile.(record generate) (fun (program : Lambda.program) ->
        Builtin_attributes.warn_unused ();
        let tlambda =
          print_if i.ppf_dump Clflags.dump_tlambda Printlambda.lambda
            program.code
        in
        if Clflags.(should_stop_after Compiler_pass.Transl)
        then ()
        else
          tlambda |> Slambda.eval ~cu_static_data:Compilenv.get_static_data
          |> fun (static_data, lambda) ->
          { program with Lambda.code = lambda }
          |> print_if i.ppf_dump Clflags.dump_debug_uid_tables (fun ppf _ ->
              Type_shape.print_debug_uid_tables ppf)
          |> print_if i.ppf_dump Clflags.dump_rawlambda Printlambda.program
          |> Compiler_hooks.execute_and_pipe Compiler_hooks.Raw_lambda
          |> fun program ->
          let code =
            Simplif.simplify_lambda program.Lambda.code
              ~restrict_to_upstream_dwarf:!Clflags.restrict_to_upstream_dwarf
              ~gdwarf_may_alter_codegen:!Dwarf_flags.gdwarf_may_alter_codegen
          in
          { program with Lambda.code }
          |> print_if i.ppf_dump Clflags.dump_lambda Printlambda.program
          |> Compiler_hooks.execute_and_pipe Compiler_hooks.Lambda
          |> fun (program : Lambda.program) ->
          if Clflags.(should_stop_after Compiler_pass.Lambda)
          then ()
          else (
            Backend.compile_implementation ~keep_symbol_tables
              ~sourcefile:(Some (Unit_info.original_source_file i.target))
              ~prefixname:(Unit_info.prefix i.target)
              ~ppf_dump:i.ppf_dump program;
            Compilenv.save_unit_info
              (Unit_info.Artifact.filename
                 (Unit_info.artifact i.target ~extension:Backend.ext_flambda_obj))
              ~main_module_block_format:program.main_module_block_format
              ~static_data))

  let compile_from_typed i typed ~keep_symbol_tables =
    let loc = Location.in_file (Unit_info.original_source_file i.target) in
    typed
    |> Profile.(record transl)
         (Translmod.transl_implementation ~loc i.module_name)
    |> compile_from_tlambda i ~keep_symbol_tables

  type starting_point =
    | Parsing
    | Emit of Optcomp_intf.emit
    | Instantiation of
        { runtime_args : Translmod.runtime_arg list;
          main_module_block_repr : Lambda.module_representation
        }

  let starting_point_of_compiler_pass start_from =
    match (start_from : Clflags.Compiler_pass.t), Backend.emit with
    | Parsing, _ -> Parsing
    | Emit, Some emit -> Emit emit
    | _ ->
      Misc.fatal_errorf "Cannot start from %s"
        (Clflags.Compiler_pass.to_string start_from)

  let implementation_aux ~start_from ~source_file ~output_prefix
      ~keep_symbol_tables
      ~(compilation_unit : Compile_common.compilation_unit_or_inferred) =
    let unit_info =
      unit_info_from_cu_or_output_prefix ~source_file Impl ~output_prefix
        ~compilation_unit
    in
    with_info ~dump_ext:Backend.ext_flambda_obj unit_info @@ fun info ->
    if !Oxcaml_flags.internal_assembler
    then Emitaux.binary_backend_available := true;
    Compilenv.reset info.target;
    match start_from with
    | Parsing ->
      let backend info
          ({ structure; coercion; argument_interface; _ } as impl :
            Typedtree.implementation) =
        let argument_coercion =
          match argument_interface with
          | Some { ai_coercion_from_primary; ai_signature = _ } ->
            Some ai_coercion_from_primary
          | None -> None
        in
        Compilenv.set_laws (Laws_gen.generate impl);
        let typed = structure, coercion, argument_coercion in
        if not (Config.flambda || Config.flambda2) then Clflags.set_oclassic ();
        compile_from_typed info typed ~keep_symbol_tables
      in
      Compile_common.implementation
        ~hook_parse_tree:(Compiler_hooks.execute Compiler_hooks.Parse_tree_impl)
        ~hook_typed_tree:(fun (impl : Typedtree.implementation) ->
          Compiler_hooks.execute Compiler_hooks.Typed_tree_impl impl)
        info ~backend
    | Emit emit -> emit info (* Emit assembly directly from Linear IR *)
    | Instantiation { runtime_args; main_module_block_repr } ->
      (match !Clflags.as_argument_for with
      | Some _ ->
        (* CR lmaurer: Needs nicer error message (this is a user error) *)
        Misc.fatal_error
          "-as-argument-for is not allowed (and not needed) with -instantiate"
      | None -> ());
      let impl =
        Translmod.transl_instance info.module_name ~runtime_args
          ~main_module_block_repr
      in
      if not (Config.flambda || Config.flambda2) then Clflags.set_oclassic ();
      compile_from_tlambda info impl ~keep_symbol_tables

  (** Native compilation of files of Lean's LCNF code. *)
  let lcnf_implementation ~source_file ~output_prefix ~keep_symbol_tables =
    (match !Clflags.stop_after with
    | Some pass ->
      Location.raise_errorf
        ~loc:(Location.in_file source_file)
        "-stop-after %s is not supported for LCNF files, which are always \
         compiled to the end"
        (Clflags.Compiler_pass.to_string pass)
    | None -> ());
    if !Clflags.print_types
    then
      Location.raise_errorf
        ~loc:(Location.in_file source_file)
        "-i is not supported for LCNF files: the interface of their unit is \
         the .mli file that the exporter writes with them";
    let unit_info =
      unit_info_from_cu_or_output_prefix ~source_file Impl ~output_prefix
        ~compilation_unit:Inferred_from_output_prefix
    in
    with_info ~dump_ext:Backend.ext_flambda_obj unit_info @@ fun info ->
    if !Oxcaml_flags.internal_assembler
    then Emitaux.binary_backend_available := true;
    Compilenv.reset info.target;
    (* The unit declares no C primitives. Those of an OxCaml file compiled
       earlier by the same command would otherwise be referenced by this unit
       (see [Asmgen.end_gen_implementation]). *)
    Translmod.primitive_declarations := [];
    (* As for an implementation with an interface, the unit records the digest
       of its interface, against which the linker checks clients. *)
    let cmi = Unit_info.cmi info.target in
    if not (Sys.file_exists (Unit_info.Artifact.filename cmi))
    then
      Location.raise_errorf
        ~loc:(Location.in_file source_file)
        "Could not find %s, the compiled interface of this unit: compile its \
         .mli file first"
        (Unit_info.Artifact.filename cmi);
    let (_ : Types.signature * Mode.Staticity.Const.t) =
      Env.read_signature (Compilation_unit.name info.module_name) cmi
    in
    (* Every unit compiled from Lean imports the interface Lean_from_lcnf. When
       the record of the unit's compilation is missing, including under -opaque,
       the digest of this interface tells the linker that the unit's .cmx file
       was compiled from Lean. *)
    (match
       Env.crc_of_unit (Compilation_unit.Name.of_string "Lean_from_lcnf")
     with
    | (_ : Digest.t) -> ()
    | exception Not_found ->
      Location.raise_errorf
        ~loc:(Location.in_file source_file)
        "Cannot find the Lean runtime (lean_from_lcnf.cmi): add -I \
         +lean_runtime, or reinstall the runtime of this compiler");
    match Backend.compile_lcnf with
    | None ->
      Location.raise_errorf
        ~loc:(Location.in_file source_file)
        "This compiler cannot compile LCNF files"
    | Some compile_lcnf ->
      Misc.try_finally ?always:None
        ~exceptionally:Misc.remove_successful_output_files (fun () ->
          (* Lean's own compiler does not fuse floating-point operations, so
             they are not fused here either: a fused multiply-add rounds once
             rather than twice. The CFG passes that are not yet enabled by
             default are enabled here, since they benefit the loops that make up
             Lean code. *)
          let main_module_block_format =
            Misc.protect_refs
              [ R (Oxcaml_flags.float_op_fusion, false);
                R (Oxcaml_flags.cfg_block_layout, true);
                R (Oxcaml_flags.cfg_merge_blocks, true);
                R (Oxcaml_flags.cfg_value_propagation_float, true);
                R (Oxcaml_flags.cfg_value_propagation_flow, true);
                R (Oxcaml_flags.cfg_copy_propagation, true);
                R (Oxcaml_flags.align_loops, true) ]
              (fun () ->
                compile_lcnf ~keep_symbol_tables ~source_file
                  ~prefixname:(Unit_info.prefix info.target)
                  ~ppf_dump:info.ppf_dump ~compilation_unit:info.module_name)
          in
          (* The .cmx file is written under another name, and renamed once the
             compilation has succeeded. A later compilation of the same command
             that fails removes the files registered by
             [Misc.protect_output_to_file], which then no longer include this
             one. The driver compiles the units of Lean's libraries in the
             command that first needs them, and the next command would otherwise
             compile them all again. *)
          let cmx =
            Unit_info.artifact info.target ~extension:Backend.ext_flambda_obj
            |> Unit_info.Artifact.filename
          in
          let unfinished = cmx ^ ".tmp" in
          (* An existing file of that name is removed, not written through. *)
          (try Sys.remove unfinished with Sys_error _ -> ());
          Compilenv.save_unit_info unfinished ~main_module_block_format
            ~static_data:(Slambda.CU_data.empty ());
          Warnings.check_fatal ();
          Sys.rename unfinished cmx)

  let implementation ~start_from ~source_file ~output_prefix ~keep_symbol_tables
      =
    if Filename.check_suffix source_file ".lcnf"
    then lcnf_implementation ~source_file ~output_prefix ~keep_symbol_tables
    else
      let start_from = start_from |> starting_point_of_compiler_pass in
      implementation_aux ~start_from ~source_file ~output_prefix
        ~keep_symbol_tables ~compilation_unit:Inferred_from_output_prefix

  let instance ~source_file ~output_prefix ~compilation_unit ~runtime_args
      ~main_module_block_repr ~keep_symbol_tables =
    let start_from = Instantiation { runtime_args; main_module_block_repr } in
    implementation_aux ~start_from ~source_file ~output_prefix
      ~keep_symbol_tables ~compilation_unit:(Exactly compilation_unit)

  module Link = Optlink.Make (Backend)

  module Link_input = struct
    include Backend
    include Link
  end

  include Link
  include Optpackager.Make (Link_input)
  include Optlibrarian.Make (Link_input)

  let read_unit_info file : Instantiator.unit_info =
    let unit_info, _crc = Compilenv.read_unit_info file in
    let { Cmx_format.ui_unit; ui_format; _ } = unit_info in
    { Instantiator.ui_unit; ui_format }

  let instantiate ~src ~args targetcmx =
    Instantiator.instantiate ~src ~args targetcmx
      ~expected_extension:ext_flambda_obj ~read_unit_info
      ~compile:(instance ~keep_symbol_tables:false)

  let compile_program info program =
    if !Oxcaml_flags.internal_assembler
    then Emitaux.binary_backend_available := true;
    Compilenv.reset info.Compile_common.target;
    if not (Config.flambda || Config.flambda2) then Clflags.set_oclassic ();
    compile_from_tlambda info program ~keep_symbol_tables:false

  let functorize input_module_names target =
    (* [impl_ext] is the extension without its leading dot. *)
    let impl_ext =
      let ext = ext_flambda_obj in
      String.sub ext 1 (String.length ext - 1)
    in
    Functorizer.functorize input_module_names target ~with_info ~impl_ext
      ~read_format:(fun filename ->
        let unit_info, _crc = Compilenv.read_unit_info filename in
        unit_info.ui_format)
      ~compile_program
end

let native ?lcnf_to_cmm unix
    ~flambda2:
      (lambda_to_cmm :
        ppf_dump:Format.formatter ->
        prefixname:string ->
        machine_width:Target_system.Machine_width.t ->
        keep_symbol_tables:bool ->
        Lambda.program ->
        Cmm.phrase list) =
  (module Make (struct
    let backend = Compile_common.Native

    let supports_metaprogramming = true

    let ext_asm = Config.ext_asm

    let ext_obj = Config.ext_obj

    let ext_lib = Config.ext_lib

    let ext_flambda_obj = ".cmx"

    let ext_flambda_lib = ".cmxa"

    let default_executable_name = Config.default_executable_name

    let link = Asmlink.link unix

    let link_shared target objfiles ~genfns ~units_tolink ~ppf_dump =
      Asmlink.link_shared unix target objfiles ~genfns ~units_tolink ~ppf_dump

    let emit : Optcomp_intf.emit option =
      Some
        (fun info ->
          Asmgen.compile_implementation_linear unix
            (Unit_info.prefix info.target)
            ~progname:(Unit_info.original_source_file info.target)
            ~ppf_dump:info.ppf_dump)

    let compile_lcnf =
      Option.map
        (fun lcnf_to_cmm ~keep_symbol_tables ~source_file ~prefixname ~ppf_dump
             ~compilation_unit ->
          let machine_width = Target_system.Machine_width.Sixty_four in
          let main_module_block_format = ref None in
          (* There is no Lambda code, since the Cmm is produced directly from
             the file. *)
          let program : Lambda.program =
            { compilation_unit;
              main_module_block_format =
                Mb_struct { mb_repr = Module_value_only { field_count = 0 } };
              required_globals = Compilation_unit.Set.empty;
              code = Lambda.lambda_unit
            }
          in
          Asmgen.compile_implementation unix
            ~pipeline:
              (Direct_to_cmm
                 (fun ~ppf_dump ~prefixname (_ : Lambda.program) ->
                   let cmm, format =
                     lcnf_to_cmm ~ppf_dump ~prefixname ~machine_width
                       ~keep_symbol_tables ~compilation_unit ~source_file
                       ~runtime_field:(Lean_lookup.runtime_field ~source_file)
                       ~imported_unit:
                         (Lean_lookup.imported_unit ~source_file
                            ~importer:compilation_unit)
                   in
                   main_module_block_format := Some format;
                   cmm))
            ~sourcefile:(Some source_file) ~prefixname ~ppf_dump program;
          match !main_module_block_format with
          | Some format -> format
          | None ->
            Misc.fatal_error
              "Optcompile.compile_lcnf: the LCNF file was not translated")
        lcnf_to_cmm

    let link_partial target objfiles =
      let exitcode = Ccomp.call_linker Ccomp.Partial target objfiles "" in
      if exitcode <> 0 then raise (Linkenv.Error (Linking_error exitcode))

    let create_archive archive_name objfile_list =
      if Ccomp.create_archive archive_name objfile_list <> 0
      then raise (Linkenv.Error (Archiver_error archive_name))

    let compile_implementation ~keep_symbol_tables ~sourcefile ~prefixname
        ~ppf_dump program =
      let machine_width = Target_system.Machine_width.Sixty_four in
      Asmgen.compile_implementation unix
        ~pipeline:
          (Direct_to_cmm (lambda_to_cmm ~machine_width ~keep_symbol_tables))
        ~sourcefile ~prefixname ~ppf_dump program

    (* These are the dependencies of otherlibs/eval. *)
    let extra_libraries_for_eval =
      [ "unix/unix";
        "compiler-libs/ocamlcommon";
        "compiler-libs/ocamlfrontend";
        "compiler-libs/ocamloptcomp";
        "dynlink/dynlink";
        "compiler-libs/ocamlopttoplevel";
        "ocaml-jit/jit" ]

    let support_files_for_eval () =
      List.map (fun lib -> lib ^ ext_flambda_lib) extra_libraries_for_eval

    (* Add the directories in which the support libraries are found, so that
       their C stubs, and the .cmi and .cmx files needed for quotes, come from
       the same place as the libraries themselves. A library which cannot be
       found is reported when the linker reads it. *)
    let set_load_path_for_eval () =
      support_files_for_eval ()
      |> List.filter_map (fun file ->
          match Load_path.find file with
          | path -> Some (Filename.dirname path)
          | exception Not_found -> None)
      |> List.fold_left
           (fun dirs dir -> if List.mem dir dirs then dirs else dirs @ [dir])
           []
      |> List.iter
           (Load_path.add_dir { visibility = Visible; cmx_guaranteed = true })
  end) : S)

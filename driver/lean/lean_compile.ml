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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

type error =
  | Not_native
  | Classic_mode
  | Stop_after of string
  | Print_types
  | Interface_not_found of string
  | Marker_not_found

exception Error of Location.t * error

let error ~source_file error =
  raise (Error (Location.in_file source_file, error))

type lcnf_to_cmm =
  ppf_dump:Format.formatter ->
  prefixname:string ->
  machine_width:Target_system.Machine_width.t ->
  compilation_unit:Compilation_unit.t ->
  runtime_field:(string -> int option) ->
  imported_unit:(string -> Compilation_unit.t) ->
  stub_missing_externs:bool ->
  library_unit:bool ->
  string ->
  Cmm.phrase list * Lambda.main_module_block_format * Compilation_unit.Set.t

(* The backend flags whose default for an LCNF file is not their default for
   an OxCaml file, each with the name of its option and its default for an
   LCNF file. Lean's own compiler does not fuse floating-point operations, so
   they are not fused here either: a fused multiply-add rounds once rather
   than twice. The CFG passes that are not yet enabled by default are enabled,
   since they benefit the loops that make up Lean code.

   The heap of the compiler is not compacted before a unit is assembled, as
   with [-heap-reduction-threshold -1]. With the default threshold, the heap
   is compacted once more words than the threshold have been allocated in the
   major heap since the process started (see [Emitaux.reduce_heap_size]). The
   driver compiles the units of Lean's libraries in one process. After the
   first hundred or so, the heap would be compacted for every unit, which
   takes several times as long as compiling the unit. Without compaction the
   heap is two to three times as large. *)
let backend_defaults =
  let open Oxcaml_flags in
  [
    ("float-op-fusion", float_op_fusion, false);
    ("cfg-block-layout", cfg_block_layout, true);
    ("cfg-merge-blocks", cfg_merge_blocks, true);
    ("cfg-value-propagation-float", cfg_value_propagation_float, true);
    ("cfg-value-propagation-flow", cfg_value_propagation_flow, true);
    ("cfg-copy-propagation", cfg_copy_propagation, true);
    ("align-loops", align_loops, true);
  ]

let backend_flags ~argv =
  let given name =
    Array.exists
      (fun argument ->
        String.equal argument ("-" ^ name)
        || String.equal argument ("-no-" ^ name))
      argv
  in
  let heap_reduction_threshold =
    if given "heap-reduction-threshold" then
      !Oxcaml_flags.heap_reduction_threshold
    else -1
  in
  Misc.R (Oxcaml_flags.heap_reduction_threshold, heap_reduction_threshold)
  :: List.map
       (fun (name, flag, default) ->
         Misc.R (flag, if given name then !flag else default))
       backend_defaults

(* Calls [f] with the optimisation level [-O3] if neither the command line nor
   [OCAMLPARAM] gives a level. The settings that a level changes are restored
   afterwards, since the command can also compile OxCaml files. The parameters
   of inlining that have an option of their own keep the values given to these
   options, which take precedence over those of the level (see
   [Arg_helper.get]). *)
let with_default_opt_level f =
  match !Oxcaml_flags.opt_level with
  | Set (Oclassic | O2 | O3 | O4) -> f ()
  | Default ->
      let open Oxcaml_flags.Flambda2.Inlining in
      let restored flag = Misc.R (flag, !flag) in
      Misc.protect_refs
        [
          restored Oxcaml_flags.opt_level;
          restored max_depth;
          restored max_rec_depth;
          restored call_cost;
          restored alloc_cost;
          restored prim_cost;
          restored branch_cost;
          restored indirect_call_cost;
          restored poly_compare_cost;
          restored small_function_size;
          restored large_function_size;
          restored small_functor_size;
          restored large_functor_size;
          restored threshold;
        ]
        (fun () ->
          Clflags.set_o3 ();
          f ())

(* Compiles the LCNF file to an object file, and returns the format of the
   module block of its unit. *)
let compile unix ~lcnf_to_cmm ~required_units ~library_unit ~source_file
    (info : Compile_common.info) =
  let compilation_unit = info.module_name in
  let machine_width = Target_system.Machine_width.Sixty_four in
  let main_module_block_format = ref None in
  (* There is no Lambda code, since the Cmm is produced directly from the
     file. *)
  let program : Lambda.program =
    {
      compilation_unit;
      main_module_block_format =
        Mb_struct { mb_repr = Module_value_only { field_count = 0 } };
      required_globals = Compilation_unit.Set.empty;
      code = Lambda.lambda_unit;
    }
  in
  Asmgen.compile_implementation unix
    ~pipeline:
      (Direct_to_cmm
         (fun ~ppf_dump ~prefixname (_ : Lambda.program) ->
           let imported_unit =
             Lean_lookup.imported_unit ~source_file ~importer:compilation_unit
           in
           let cmm, format, required_globals =
             lcnf_to_cmm ~ppf_dump ~prefixname ~machine_width ~compilation_unit
               ~runtime_field:(Lean_lookup.runtime_field ~source_file)
               ~imported_unit
               ~stub_missing_externs:!Oxcaml_flags.Lean.stub_missing_externs
               ~library_unit source_file
           in
           Compilation_unit.Set.iter Compilenv.require_global required_globals;
           List.iter
             (fun unit -> Compilenv.require_global (imported_unit unit))
             required_units;
           main_module_block_format := Some format;
           cmm))
    ~sourcefile:(Some source_file)
    ~prefixname:(Unit_info.prefix info.target)
    ~ppf_dump:info.ppf_dump program;
  match !main_module_block_format with
  | Some format -> format
  | None ->
      Misc.fatal_error "Lean_compile.compile: the LCNF file was not translated"

let implementation unix ~lcnf_to_cmm ~backend_flags ~required_units
    ~library_unit ~source_file ~output_prefix =
  if not (Clflags.target_is_native ()) then error ~source_file Not_native;
  (* The translator produces Flambda terms for Simplify, which classic mode
     does not run. *)
  if Oxcaml_flags.Flambda2.classic_mode_is_enabled () then
    error ~source_file Classic_mode;
  (match !Clflags.stop_after with
  | Some pass ->
      error ~source_file (Stop_after (Clflags.Compiler_pass.to_string pass))
  | None -> ());
  if !Clflags.print_types then error ~source_file Print_types;
  let unit_info =
    Compile_common.unit_info_from_cu_or_output_prefix ~source_file Impl
      ~output_prefix ~compilation_unit:Inferred_from_output_prefix
  in
  Compile_common.with_info ~backend:(Opt Native) ~tool_name:"ocamlopt"
    ~dump_ext:"cmx" unit_info
  @@ fun info ->
  if !Oxcaml_flags.internal_assembler then
    Emitaux.binary_backend_available := true;
  Compilenv.reset info.target;
  (* As for an implementation with an interface, the unit records the digest
     of its interface, against which the linker checks clients. *)
  let cmi = Unit_info.cmi info.target in
  if not (Sys.file_exists (Unit_info.Artifact.filename cmi)) then
    error ~source_file (Interface_not_found (Unit_info.Artifact.filename cmi));
  let (_ : Types.signature * Mode.Staticity.Const.t) =
    Env.read_signature (Compilation_unit.name info.module_name) cmi
  in
  if not (Lean_records.import_lean_from_lcnf ()) then
    error ~source_file Marker_not_found;
  Misc.try_finally ?always:None
    ~exceptionally:Misc.remove_successful_output_files (fun () ->
      let main_module_block_format =
        (* The unit declares no C primitives. Those of an OxCaml file compiled
           earlier by the same command would otherwise be referenced by this
           unit (see [Asmgen.end_gen_implementation]). *)
        Misc.protect_refs
          (Misc.R (Translmod.primitive_declarations, []) :: backend_flags)
          (fun () ->
            with_default_opt_level (fun () ->
                compile unix ~lcnf_to_cmm ~required_units ~library_unit
                  ~source_file info))
      in
      (* The .cmx file is written under another name, and renamed once the
         compilation has succeeded. A later compilation of the same command
         that fails removes the files registered by
         [Misc.protect_output_to_file], which then no longer include this one.
         The driver compiles the units of Lean's libraries in the command that
         first needs them, and the next command would otherwise compile them
         all again. The other name is that of a new file in the directory of
         the .cmx file, so no existing file is replaced, and the file is
         renamed within one file system. The file has the permissions that
         [open_out] would give it. *)
      let cmx = Unit_info.Artifact.filename (Unit_info.cmx info.target) in
      let unfinished, channel =
        Filename.open_temp_file ~mode:[ Open_binary ] ~perms:0o666
          ~temp_dir:(Filename.dirname cmx) (Filename.basename cmx) ".tmp"
      in
      close_out channel;
      Misc.try_finally ?always:None
        ~exceptionally:(fun () -> Misc.remove_file unfinished)
        (fun () ->
          let unit =
            Compilenv.build_unit_info ~main_module_block_format
              ~static_data:(Slambda.CU_data.empty ())
          in
          Compilenv.write_unit_info
            { unit with ui_compiled_from_lean = true }
            unfinished;
          Warnings.check_fatal ();
          Sys.rename unfinished cmx))

let report_error ppf error =
  let open Format_doc in
  match error with
  | Not_native ->
      fprintf ppf
        "LCNF files are compiled to native code only: use ocamlopt for native \
         code"
  | Classic_mode ->
      fprintf ppf "LCNF files cannot be compiled in classic mode (-Oclassic)"
  | Stop_after pass ->
      fprintf ppf
        "-stop-after %s is not supported for LCNF files, which are always \
         compiled to the end"
        pass
  | Print_types ->
      fprintf ppf
        "-i is not supported for LCNF files: the interface of their unit is an \
         .mli file, which is compiled before them"
  | Interface_not_found cmi ->
      fprintf ppf
        "Could not find %s, the compiled interface of this unit: compile its \
         .mli file first"
        cmi
  | Marker_not_found ->
      fprintf ppf
        "Cannot find the Lean runtime (lean_from_lcnf.cmi): add -I \
         +lean_runtime, or reinstall the runtime of this compiler"

let () =
  Location.register_error_of_exn (function
    | Error (loc, error) ->
        Some (Location.error_of_printer ~loc report_error error)
    | _ -> None)

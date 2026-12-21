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

let ( / ) = Filename.concat

type error =
  | Inconsistent_units of { file : string; other_file : string; unit : string }
  | Missing_record of {
      file : string;
      unit : string;
      record : string;
      with_library : bool;
    }
  | Unfinished_record of { file : string; record : string; unit : string }
  | Stale_record of {
      file : string;
      record : string;
      unit : string;
      object_file : string;
    }
  | Malformed_record of string
  | Output_in_library of { output : string; library : string }
  | Unlisted_companion of { file : string; found : string; name : string }

exception Error of error

let entry_point unit main =
  let arguments = Lean_records.arguments main in
  let exit_code = Lean_records.exit_code main in
  [
    Printf.sprintf
      "(* The entry point of a program, made by ocamlopt for the Lean module \
       of unit %s. *)"
      unit;
    "let () =";
    "  Lean_program.start ();";
    "  Lean_program.run (fun () ->";
    Printf.sprintf "    match %s.main %s() with" unit
      (if arguments then "(Lean_program.arguments ()) " else "");
    (if exit_code then "    | Ok code -> exit code" else "    | Ok () -> ()");
    "    | Error error ->";
    "      Lean_program.uncaught_error";
    "        (Init__System__IOError.io_error_to_string error))";
  ]

(* The [.cmx] file that the linker uses for an object on its command line,
   if the object is a [.cmx] file. The linker looks up in the load path any
   file that does not exist as given. *)
let find_unit_file ~obj_ext file =
  if not (Filename.check_suffix file obj_ext) then None
  else try Some (Load_path.find file) with Not_found -> None

(* Fails if one [.cmx] file of the link was compiled against a different
   version of the unit of another. The linker would report this without
   naming the files. *)
let check_unit_versions ~obj_ext objects =
  let units =
    List.filter_map
      (fun object_file ->
        match find_unit_file ~obj_ext object_file with
        | None -> None
        | Some file -> (
            match Compilenv.read_unit_info file with
            | info, crc -> Some (file, info, crc)
            | exception (Compilenv.Error _ | Sys_error _) -> None))
      objects
  in
  let files = Hashtbl.create 16 in
  (* If several files define a unit, imports are checked against the first. *)
  List.iter
    (fun (file, (info : Cmx_format.unit_infos), crc) ->
      let name = Compilation_unit.name_as_string info.ui_unit in
      if not (Hashtbl.mem files name) then Hashtbl.add files name (file, crc))
    units;
  List.iter
    (fun (file, (info : Cmx_format.unit_infos), _) ->
      List.iter
        (fun import ->
          let name =
            Compilation_unit.Name.to_string (Import_info.name import)
          in
          match Import_info.crc import with
          | None -> ()
          | Some expected -> (
              match Hashtbl.find_opt files name with
              | Some (other_file, crc) when not (String.equal crc expected) ->
                  raise
                    (Error
                       (Inconsistent_units { file; other_file; unit = name }))
              | Some _ | None -> ()))
        info.ui_imports_cmx)
    units

(* The name of the unit of a [.cmx] file, if it is that of a unit compiled
   from Lean. Such a unit imports the interface of the runtime's Lean_from_lcnf with the runtime's
   digest, as opposed to a project's module of the same name. Every unit
   compiled from Lean imports it, and no other unit needs to. A pack is
   excluded: it inherits the imports of its members, and is treated like
   other units. [marker] is the runtime's digest. It is only forced for a
   unit that imports an interface of that name, so that a link without such a
   unit does not depend on the Lean runtime. *)
let unit_compiled_from_lean ~marker file =
  match Compilenv.read_unit_info file with
  | info, _ -> (
      match info.Cmx_format.ui_defines with
      | _ :: _ :: _ -> None
      | [] | [ _ ] -> (
          match Lean_records.find_lean_from_lcnf info.ui_imports_cmi with
          | None -> None
          | Some import -> (
              match (Import_info.crc import, Lazy.force marker) with
              | Some crc, Some runtime when String.equal crc runtime ->
                  Some (Compilation_unit.name_as_string info.ui_unit)
              | Some _, Some _ | None, _ | _, None -> None)))
  | exception (Compilenv.Error _ | Sys_error _) -> None

(* For a [.cmx] file that this compiler produced from a Lean module, returns
   the [.cmx] file as the linker finds it, the unit, and how to run the
   module's [main]. The record of the unit must show that the [.cmx] file
   and its object file are the files that were produced.

   The object file, and the record with -lean-library, are located as the
   linker locates the object file of a [.cmx] file (see
   [Optlink.find_companion_object_file]). They are beside the [.cmx] file,
   unless a manifest names that file without its extension. In that case they
   are looked up in the load path, under the name of [requested] with their
   own extensions, so the manifest must list them. *)
let lean_unit ~record_of ~marker ~obj_ext requested =
  match
    Option.bind (find_unit_file ~obj_ext requested) (fun file ->
        Option.map
          (fun unit -> (file, unit))
          (unit_compiled_from_lean ~marker file))
  with
  | None -> None
  | Some (file, unit) -> (
      let beside extension =
        if Filename.check_suffix file obj_ext then
          Filename.chop_suffix file obj_ext ^ extension
        else
          let name = Filename.chop_suffix requested obj_ext ^ extension in
          try Load_path.find name
          with Not_found ->
            raise
              (Error
                 (Unlisted_companion { file = requested; found = file; name }))
      in
      let record = record_of ~beside unit in
      let object_file = beside Config.ext_obj in
      match
        List.map (String.split_on_char ' ') (Lean_paths.read_lines record)
      with
      | [] when not (Sys.file_exists record) ->
          raise
            (Error
               (Missing_record
                  {
                    file;
                    unit;
                    record;
                    with_library = Option.is_some !Oxcaml_flags.lean_library;
                  }))
      | [] -> raise (Error (Unfinished_record { file; record; unit }))
      | [ [ "cmx"; cmx ]; [ "object"; obj ]; "main" :: main ] ->
          let main = Lean_records.main_of_words ~file:record main in
          if
            String.equal cmx (Lean_records.digest file)
            && Sys.file_exists object_file
            && String.equal obj (Lean_records.digest object_file)
          then Some (file, unit, main)
          else raise (Error (Stale_record { file; record; unit; object_file }))
      | _ :: _ -> raise (Error (Malformed_record record)))

(* The size of a fiber stack, in words. This is the size of the main stack,
   unless the limit on the stack size has been raised. *)
let task_fiber_stack = "Xfiber_stack_size=1M"

(* The size of the minor heap, in words, that [Lean_program.start] sets. A
   domain created later starts with the size that the program started with,
   and would otherwise run a collection to enlarge its minor heap as it starts
   (see [Lean_task_pool.adopt_minor_heap]). *)
let minor_heap = "s=8M"

(* Adds [parameter], of the form [NAME=VALUE], to the runtime parameters of
   the program, unless -ocamlrunparam already sets NAME. *)
let add_runtime_parameter parameter =
  let given = !Clflags.ocamlrunparam in
  let name = String.sub parameter 0 (String.index parameter '=' + 1) in
  let is_set =
    List.exists
      (String.starts_with ~prefix:name)
      (String.split_on_char ',' given)
  in
  if not is_set then
    Clflags.ocamlrunparam :=
      if String.equal given "" then parameter else given ^ "," ^ parameter

let set_task_fibers () = add_runtime_parameter task_fiber_stack

(* The driver adds an entry point for the [main] of the last unit of the
   link only. When that unit is compiled from Lean, no OxCaml code follows
   it that could call the [main] of an earlier unit, so that [main] is never
   run. Lean's own compiler runs [main] wherever its module is in the
   link. *)
let warn_about_mains_not_run found =
  match List.rev found with
  | (_, Some (_, last, last_main)) :: earlier -> (
      match
        List.filter_map
          (function
            | _, Some (_, unit, Some (_ : Lean_records.main)) -> Some unit
            | _, (None | Some (_, _, None)) -> None)
          (List.rev earlier)
      with
      | [] -> ()
      | not_run ->
          Printf.eprintf
            "Warning: this program does not run main of the Lean %s. The \
             driver only runs the main of the last unit linked, %s\n\
             %!"
            (match not_run with
            | [ unit ] -> "module of unit " ^ unit
            | units -> "modules of units " ^ String.concat ", " units)
            (match last_main with
            | Some (_ : Lean_records.main) -> "which is " ^ last ^ "."
            | None ->
                Printf.sprintf
                  "and that unit, %s, is a Lean module without main. Give last \
                   the unit whose main is to be run."
                  last))
  | (_, None) :: _ | [] -> ()

let link_inputs ~realpath ~readlink ~compile_entry_point ~obj_ext ~lib_ext
    objects =
  (* The locations of the records of the units compiled from Lean, and of the
     archive of the units of Lean's libraries. *)
  let record_of, lean_lib =
    match !Oxcaml_flags.lean_library with
    | None ->
        let dir = Lean_directory.lean_dir () in
        ((fun ~beside:_ unit -> dir / (unit ^ Lean_records.ext_record)), dir)
    | Some library ->
        ((fun ~beside _ -> beside Lean_records.ext_record), library)
  in
  Compmisc.init_path ();
  let found =
    let marker = lazy (Lean_records.runtime_marker_crc ~lib_ext objects) in
    List.map
      (fun file -> (file, lean_unit ~record_of ~marker ~obj_ext file))
      objects
  in
  match List.filter_map snd found with
  | [] ->
      (* The Lean code of a program can be in an archive or a pack, where
         the driver does not look for it. -lean-task-fibers then requests
         what is otherwise the default. *)
      (match !Oxcaml_flags.lean_task_fibers with
      | Set true -> set_task_fibers ()
      | Set false | Default -> ());
      objects
  | _ :: _ ->
      (match !Oxcaml_flags.lean_library with
      | None -> Lean_directory.check_owned lean_lib
      | Some library ->
          Lean_directory.check_library library;
          Lean_records.check_versions ~dir:library
            ~export:(Lean_command.export_directory ())
            ~record:false;
          (* The program must not be written into the library either. *)
          let target =
            Option.value !Clflags.output_name
              ~default:Config.default_executable_name
          in
          if
            Lean_paths.is_below
              (Lean_paths.resolved_path ~realpath ~readlink target)
              ~dir:(Lean_paths.real_path_components ~realpath ~readlink library)
          then raise (Error (Output_in_library { output = target; library })));
      List.iter Lean_paths.add_include_directory
        (lean_lib :: Lean_paths.runtime_include_dirs);
      check_unit_versions ~obj_ext objects;
      (match !Oxcaml_flags.lean_task_fibers with
      | Set true | Default -> set_task_fibers ()
      | Set false -> ());
      warn_about_mains_not_run found;
      let given library =
        List.exists
          (fun file ->
            String.equal (Filename.basename file) (Filename.basename library))
          objects
      in
      let libraries =
        List.filter
          (fun library -> not (given library))
          [
            "unix" ^ lib_ext;
            Lean_paths.runtime_archive ^ lib_ext;
            Lean_paths.explicit
              (lean_lib / (Lean_directory.library_archive ^ lib_ext));
          ]
      in
      let entry =
        match List.rev found with
        | (_, Some (file, unit, Some main)) :: _ ->
            let output_prefix = Lean_paths.temporary ("Lean_main_of_" ^ unit) in
            let source_file = output_prefix ^ ".ml" in
            Lean_paths.write_lines source_file (entry_point unit main);
            add_runtime_parameter minor_heap;
            (* The interface of the unit must be the one beside its [.cmx]
               file, so that directory is searched first, before the current
               directory and those of OCAMLPARAM. (OxCaml searches the
               current directory first unless -nocwd, then the last of
               [Compenv.first_include_dirs], ..., the last of
               [Clflags.include_dirs], ...) *)
            let dir path : Clflags.include_dir =
              { path; cmx_guaranteed = false }
            in
            (* Lean's [main] can be inlined into the entry point, so its
               floating-point operations must not be fused there either. *)
            Misc.protect_refs
              [
                R (Oxcaml_flags.float_op_fusion, false);
                R (Clflags.no_cwd, true);
                R
                  ( Compenv.first_include_dirs,
                    !Compenv.first_include_dirs
                    @ (if !Clflags.no_cwd then []
                       else [ dir Filename.current_dir_name ])
                    @ [ dir (Filename.dirname file) ] );
              ]
              (fun () -> compile_entry_point ~source_file ~output_prefix);
            [ Lean_paths.explicit (output_prefix ^ obj_ext) ]
        | (_, (None | Some (_, _, None))) :: _ | [] -> []
      in
      (* The libraries come first, so that OxCaml code before the first unit
         compiled from Lean can use them too. *)
      libraries @ objects @ entry

let report_error_doc ppf = function
  | Inconsistent_units { file; other_file; unit } ->
      Format_doc.fprintf ppf
        "Cannot link %s with %s: %s was compiled against a version of unit %s \
         different from the one in %s. Recompile it against %s, or link the \
         %s.cmx that it was compiled against: the two may come from different \
         directories that both contain the unit."
        file other_file file unit other_file other_file unit
  | Missing_record { file; unit; record; with_library } ->
      Format_doc.fprintf ppf
        "Cannot link %s: it was made from the Lean module of unit %s (it \
         imports Lean_from_lcnf), but %s, the record of how it was compiled, \
         is missing. %s"
        file unit record
        (if with_library then "Compile the module again."
         else
           "If the module was compiled with another Lean directory (for \
            example, from another working directory) or with -lean-library, \
            give -lean-dir or -lean-library to the link as well. Otherwise, \
            compile the module again.")
  | Unfinished_record { file; record; unit } ->
      Format_doc.fprintf ppf
        "Cannot link %s: %s records that ocamlopt started to compile the Lean \
         module of unit %s and did not finish. Compile the module again."
        file record unit
  | Stale_record { file; record; unit; object_file } ->
      Format_doc.fprintf ppf
        "Cannot link %s: %s records the last compilation by ocamlopt of the \
         Lean module of unit %s, and %s and %s are not the files produced by \
         that compilation. Compile the module again and link the files that \
         this produces. Compiling the .lcnf file of a Lean module directly, \
         which is intended only for the driver and for tests, does not update \
         %s."
        file record unit file object_file record
  | Malformed_record record ->
      Format_doc.fprintf ppf
        "%s: unexpected contents (expected the lines cmx DIGEST and object \
         DIGEST, then main followed by how to run main)"
        record
  | Output_in_library { output; library } ->
      Format_doc.fprintf ppf
        "The output %s would be in the Lean library %s, which is never changed \
         once complete: write it elsewhere."
        output library
  | Unlisted_companion { file; found; name } ->
      Format_doc.fprintf ppf
        "Cannot link %s: it was made from a Lean module, and a manifest names \
         it %s, without its extension. %s is therefore looked up in the same \
         way, and no manifest lists it: add an entry for it."
        file found name

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc

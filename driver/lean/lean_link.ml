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
  | Other_compilation of { file : string; other_file : string; unit : string }
  | Two_compilations of { file : string; other_file : string; unit : string }
  | No_compilation of { file : string; record : string; unit : string }
  | No_runtime of string
  | Unknown_lean_unit of string
  | Other_runtime of { file : string; runtime : string }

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
    (if exit_code then "    | Ok code -> exit (Lean_types.Uint32.to_int code)"
     else "    | Ok () -> ()");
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

(* The digest under which a list of imported interfaces names
   Lean_from_lcnf, if it names that interface. *)
let lean_from_lcnf_crc imports =
  Option.bind (Lean_records.find_lean_from_lcnf imports) Import_info.crc

(* Whether an imported interface is the Lean_from_lcnf of a Lean runtime, as
   opposed to a project's module of the same name. [markers] are the digests
   of that interface for the runtimes that the link knows (see
   [runtime_markers]). They are only forced for an interface of that name,
   so that a link without such an import does not depend on the Lean
   runtime. *)
let is_marker ~markers import =
  match lean_from_lcnf_crc [ import ] with
  | None -> false
  | Some crc -> List.exists (String.equal crc) (Lazy.force markers)

(* What an archive given to the link records about its units. A file that is
   not an archive, or that cannot be read, has no units. An error of the
   lookup itself, such as a manifest that cannot be read, is not caught: the
   linker would not meet it again, since the load path reads each manifest
   once. *)
let read_archive ~lib_ext file =
  if not (Filename.check_suffix file lib_ext) then None
  else
    match Load_path.find file with
    | exception Not_found -> None
    | path -> (
        match Compilenv.read_library_info path with
        | info -> Some info
        | exception (Compilenv.Error _ | Sys_error _) -> None)

let unit_names (info : Cmx_format.library_infos) =
  List.map
    (fun (unit : Cmx_format.lib_unit_info) ->
      Compilation_unit.name_as_string unit.li_name)
    info.lib_units

let runtime_unit = "Lean_runtime"
let lean_from_lcnf_unit = "Lean_from_lcnf"

(* Whether a file of the link gives the Lean runtime: it has the name of the
   archive of the runtime, or is an archive that contains the unit
   Lean_runtime. The driver does not add the runtime to such a link. *)
let gives_runtime ~lib_ext file library =
  String.equal (Filename.basename file) (Lean_paths.runtime_archive ^ lib_ext)
  ||
  match library with
  | Some info -> List.exists (String.equal runtime_unit) (unit_names info)
  | None -> false

(* The units that an archive given under another name must all contain to be
   taken for a Lean runtime: the marker, the runtime's main module and the
   module that starts a program. *)
let runtime_units = [ lean_from_lcnf_unit; runtime_unit; "Lean_program" ]

(* The digests of the interface Lean_from_lcnf for the Lean runtimes that
   the link knows. These are the archives given under the name of the
   archive of the runtime, the archive that the driver would add, and the
   installed one. An archive given under another name is a Lean runtime if
   it contains all of [runtime_units]. An archive of a project that has
   units named Lean_from_lcnf and Lean_runtime is not one, and the clients of
   these units are OxCaml units. An archive that does not record the
   interface gives no digest. *)
let runtime_markers ~lib_ext objects libraries =
  let name = Lean_paths.runtime_archive ^ lib_ext in
  List.concat
    (List.map2
       (fun file library ->
         match library with
         | Some info
           when String.equal (Filename.basename file) name
                ||
                let units = unit_names info in
                List.for_all
                  (fun unit -> List.exists (String.equal unit) units)
                  runtime_units ->
             Option.to_list (Lean_records.archive_marker info)
         | Some _ | None -> [])
       objects libraries)
  @ Lean_records.runtime_markers ~lib_ext

(* The units of an archive given to the link, each with whether it was
   compiled from Lean. Such a unit imports the interface Lean_from_lcnf of a
   Lean runtime and is not a pack. The unit Lean_from_lcnf of the runtime
   itself, which imports its own interface, is not one. No record is read
   for a unit of an archive. *)
let archive_units ~markers info =
  match info with
  | None -> []
  | Some (info : Cmx_format.library_infos) ->
      (* The imports of the runtime's Lean_from_lcnf among the interfaces
         that the units of the archive import, with their positions. *)
      let markers =
        List.filter
          (fun (_, import) -> is_marker ~markers import)
          (List.mapi
             (fun index import -> (index, import))
             (Array.to_list info.lib_imports_cmi))
      in
      List.map
        (fun (unit : Cmx_format.lib_unit_info) ->
          let imports_marker (index, import) =
            Misc.Bitmap.get unit.li_imports_cmi index
            && not
                 (Import_info.has_name import
                    ~name:(Compilation_unit.name unit.li_name))
          in
          let compiled_from_lean =
            (match unit.li_defines with
              | _ :: _ :: _ -> false
              | [] | [ _ ] -> true)
            && List.exists imports_marker markers
          in
          (Compilation_unit.name_as_string unit.li_name, compiled_from_lean))
        info.lib_units

(* A [.cmx] file given to the link, as the linker finds it, with the name of
   its unit and the digest under which the unit imports the interface
   Lean_from_lcnf. [recorded] is whether a record of the driver names the
   file, which shows that the driver compiled the unit from Lean, whatever
   runtime the link finds. The record is looked for in the Lean directory and
   beside the file. A pack has no such description: it inherits the imports
   of its members, and is treated like other units.

   The object file, and the record with -lean-library, are located as the
   linker locates the object file of a [.cmx] file (see
   [Optlink.find_companion_object_file]). They are beside the [.cmx] file,
   unless a manifest names that file without its extension. In that case they
   are looked up in the load path, under the name of [requested] with their
   own extensions. An entry of a manifest or a directory of the load path
   can provide them. *)
type unit_file = {
  file : string;
  unit : string;
  runtime : string option;
  recorded : bool;
  beside : string -> string option;
}

let unit_file ~obj_ext requested =
  match find_unit_file ~obj_ext requested with
  | None -> None
  | Some file -> (
      match Compilenv.read_unit_info file with
      | exception (Compilenv.Error _ | Sys_error _) -> None
      | info, _ -> (
          match info.Cmx_format.ui_defines with
          | _ :: _ :: _ -> None
          | [] | [ _ ] ->
              let unit = Compilation_unit.name_as_string info.ui_unit in
              let beside extension =
                if Filename.check_suffix file obj_ext then
                  Some (Filename.chop_suffix file obj_ext ^ extension)
                else
                  let name = Filename.chop_suffix requested obj_ext in
                  try Some (Load_path.find (name ^ extension))
                  with Not_found -> None
              in
              let names_file record =
                match Lean_paths.read_lines record with
                | first :: _ -> (
                    match String.split_on_char ' ' first with
                    | [ "cmx"; digest ] ->
                        String.equal digest (Lean_records.digest file)
                    | _ -> false)
                | [] -> false
              in
              let runtime = lean_from_lcnf_crc info.ui_imports_cmi in
              (* Every unit compiled from Lean imports Lean_from_lcnf. No
                 record is looked for, and nothing else is read, for a unit
                 that does not: a link without Lean code reads the files
                 that the linker reads. With -lean-library the record is
                 beside the unit, and the Lean directory is not read. *)
              let recorded =
                Option.is_some runtime
                && List.exists names_file
                     ((match !Oxcaml_flags.lean_library with
                        | Some _ -> []
                        | None ->
                            [
                              Lean_directory.lean_dir ()
                              / (unit ^ Lean_records.ext_record);
                            ])
                     @ Option.to_list (beside Lean_records.ext_record))
              in
              Some { file; unit; runtime; recorded; beside }))

(* For a [.cmx] file that this compiler produced from a Lean module, returns
   the [.cmx] file as the linker finds it, the unit, and how to run the
   module's [main]. The unit is one that a record names, or that imports the
   interface Lean_from_lcnf of a Lean runtime. The record of the unit must
   show that the [.cmx] file and its object file are the files that were
   produced. The lines of the record that follow are also returned (see
   [check_compilations]). *)
let lean_unit ~record_of ~markers ~obj_ext requested
    { file; unit; runtime; recorded; beside } =
  let imports_marker =
    match runtime with
    | Some crc -> List.exists (String.equal crc) (Lazy.force markers)
    | None -> false
  in
  if not (recorded || imports_marker) then None
  else
    let beside extension =
      match beside extension with
      | Some found -> found
      | None ->
          let name = Filename.chop_suffix requested obj_ext ^ extension in
          let found = file in
          raise (Error (Unlisted_companion { file = requested; found; name }))
    in
    let record =
      match record_of unit with
      | Some record -> record
      | None -> beside Lean_records.ext_record
    in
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
    | [ "cmx"; cmx ] :: [ "object"; obj ] :: ("main" :: main) :: compilation ->
        let main = Lean_records.main_of_words ~file:record main in
        if
          String.equal cmx (Lean_records.digest file)
          && Sys.file_exists object_file
          && String.equal obj (Lean_records.digest object_file)
        then Some ((file, unit, main), (record, compilation))
        else raise (Error (Stale_record { file; record; unit; object_file }))
    | _ :: _ -> raise (Error (Malformed_record record))

(* Lean inlines the code of a module into the modules that import it, so a
   unit compiled from Lean must be linked with the compilation of each unit
   that its own compilation read. With -lean-library, the record of a unit
   identifies its compilation, and the compilation of each unit of the
   user's modules that it needs (see [Lean_records.compilation_lines]).
   OxCaml's own check of the units does not replace this: under -opaque, two
   compilations of a module with different code have the same [.cmx] file.

   [units] are the units compiled from Lean that the link is given as files,
   each with the lines of its record. The link has one compilation of each
   unit that they need:

   - Two of them must not need two compilations of one unit. This holds
     wherever that unit is: given as a file, in an archive, or not given at
     all, as when Lean inlined all of its code that is used.
   - A unit that is needed and is given as a file must be the compilation
     that is needed. No record is read for a unit of an archive, so a unit
     that is given only in an archive is not compared in this way.

   A unit of the library is not concerned: a record names no unit of the
   library, which is checked as a whole. *)
let check_compilations ~with_library units =
  (* A record of another version has no such line. Its lines [needs] are
     not those of this version: they can lack the units that the needed
     units need in turn. *)
  let compilation lines =
    List.find_map
      (function
        | [ "compilation"; version; digest ]
          when String.equal version Lean_records.record_version ->
            Some digest
        | _ -> None)
      lines
  in
  (* For each unit that is needed, the first file that needs it and the
     compilation that this file needs. *)
  let first_needs = Hashtbl.create 16 in
  List.iter
    (fun ((file, unit, _), (record, lines)) ->
      if with_library && Option.is_none (compilation lines) then
        raise (Error (No_compilation { file; record; unit }));
      List.iter
        (function
          | [ "needs"; unit; expected ] -> (
              (match
                 List.find_opt
                   (fun ((_, given, _), _) -> String.equal given unit)
                   units
               with
              | Some ((other_file, _, _), (_, other))
                when not
                       (Option.equal String.equal (compilation other)
                          (Some expected)) ->
                  raise (Error (Other_compilation { file; other_file; unit }))
              | Some _ | None -> ());
              match Hashtbl.find_opt first_needs unit with
              | None -> Hashtbl.add first_needs unit (file, expected)
              | Some (other_file, other) ->
                  if not (String.equal other expected) then
                    raise (Error (Two_compilations { file; other_file; unit })))
          | _ -> ())
        lines)
    units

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
     archive of the units of Lean's libraries. With -lean-library, the record
     of a unit is beside its [.cmx] file. *)
  let record_of, lean_lib =
    match !Oxcaml_flags.lean_library with
    | None ->
        let dir = Lean_directory.lean_dir () in
        ((fun unit -> Some (dir / (unit ^ Lean_records.ext_record))), dir)
    | Some library -> ((fun _ -> None), library)
  in
  (* A link that names a Lean library does not write the program into the
     library, whether or not it reads the library. *)
  Option.iter
    (fun library ->
      let target =
        Option.value !Clflags.output_name
          ~default:Config.default_executable_name
      in
      if
        Lean_paths.is_below
          (Lean_paths.resolved_path ~realpath ~readlink target)
          ~dir:(Lean_paths.real_path_components ~realpath ~readlink library)
      then raise (Error (Output_in_library { output = target; library })))
    !Oxcaml_flags.lean_library;
  (* The files are looked up in the load path of the linker, which the caller
     has initialised. A link without Lean code therefore looks up each file
     once, reads each manifest once and reports each alert once, as the linker
     alone does. *)
  let libraries = List.map (read_archive ~lib_ext) objects in
  let unit_files = List.map (unit_file ~obj_ext) objects in
  (* A unit that a record names was compiled with a Lean runtime, whose
     digest it imports. *)
  let markers =
    lazy
      (List.filter_map
         (function
           | Some { recorded = true; runtime; _ } -> runtime
           | Some { recorded = false; _ } | None -> None)
         unit_files
      @ runtime_markers ~lib_ext objects libraries)
  in
  let recorded =
    List.map2
      (fun requested unit_file ->
        let lean_unit = lean_unit ~record_of ~markers ~obj_ext requested in
        Option.bind unit_file lean_unit)
      objects unit_files
  in
  check_compilations
    ~with_library:(Option.is_some !Oxcaml_flags.lean_library)
    (List.filter_map Fun.id recorded);
  let found =
    List.map2
      (fun requested recorded -> (requested, Option.map fst recorded))
      objects recorded
  in
  let archives = List.map (archive_units ~markers) libraries in
  (* Every unit compiled from Lean imports the interface Lean_from_lcnf. A
     file that imports an interface of that name, and that is not known as a
     unit compiled from Lean, is a unit of a project that has its own module
     Lean_from_lcnf. The link is then given that module, as a file or in an
     archive, and the interface of that module is the one that the file
     imports. Otherwise the file was compiled from Lean, and the link has
     neither its record nor the runtime that it was compiled with. It is not
     linked as an OxCaml unit, without its libraries and its main.

     A unit imports its own interface, so the digest of the interface of a
     module Lean_from_lcnf that the link is given is the digest under which
     its file, or its archive, imports that name. *)
  let given_interfaces =
    lazy
      (List.filter_map
         (function
           | Some { unit; runtime; _ }
             when String.equal unit lean_from_lcnf_unit ->
               runtime
           | Some _ | None -> None)
         unit_files
      @ List.filter_map
          (function
            | Some info
              when List.exists
                     (String.equal lean_from_lcnf_unit)
                     (unit_names info) ->
                Lean_records.archive_marker info
            | Some _ | None -> None)
          libraries)
  in
  let check_known file crc =
    let among digests = List.exists (String.equal crc) (Lazy.force digests) in
    if not (among markers || among given_interfaces) then
      raise (Error (Unknown_lean_unit file))
  in
  List.iter2
    (fun (_, unit) unit_file ->
      match (unit, unit_file) with
      | None, Some { file; runtime = Some crc; _ } -> check_known file crc
      | None, (Some { runtime = None; _ } | None) | Some _, (Some _ | None) ->
          ())
    found unit_files;
  List.iter2
    (fun file library ->
      Option.iter (check_known file)
        (Option.bind library Lean_records.archive_marker))
    objects libraries;
  let has_lean_file =
    List.exists (fun (_, unit) -> Option.is_some unit) found
  in
  let has_lean_archive =
    List.exists
      (List.exists (fun (_, compiled_from_lean) -> compiled_from_lean))
      archives
  in
  match has_lean_file || has_lean_archive with
  | false ->
      (* The Lean code of a program can be in a pack, where the driver does
         not look for it. -lean-task-fibers then requests what is otherwise
         the default. *)
      (match !Oxcaml_flags.lean_task_fibers with
      | Set true -> set_task_fibers ()
      | Set false | Default -> ());
      objects
  | true ->
      (* The position among [objects] of the last file that gives a library
         that Lean code needs. Such a file has the name of the library, or is
         an archive that contains a unit of the library, as [is_unit]
         recognises it from the name of a unit and from whether the unit was
         compiled from Lean. The driver does not add a library that the
         command gives. *)
      let position library ~is_unit =
        let _, position =
          List.fold_left2
            (fun (index, position) file units ->
              let gives =
                String.equal (Filename.basename file)
                  (Filename.basename library)
                || List.exists is_unit units
              in
              (index + 1, if gives then Some index else position))
            (0, None) objects archives
        in
        position
      in
      let unix = "unix" ^ lib_ext in
      let runtime = Lean_paths.runtime_archive ^ lib_ext in
      let lean_lib_archive =
        Lean_paths.explicit
          (lean_lib / (Lean_directory.library_archive ^ lib_ext))
      in
      (* The driver reads the Lean directory or library for the record of a
         unit given as a file, and for the archive of the units of Lean's
         libraries, unless the command gives that archive. If the Lean code
         is all in archives, and the command names neither a Lean library nor
         a Lean directory, the archive is only added if the default Lean
         directory exists. Otherwise the linker reports the units that are
         missing, as it did before the driver examined archives.

         A unit of Lean's libraries was compiled from Lean. An OxCaml unit of
         a project can have the name of one, such as Std. *)
      let adds_lean_lib =
        Option.is_none
          (position lean_lib_archive ~is_unit:(fun (unit, compiled_from_lean) ->
               compiled_from_lean && Lean_paths.has_reserved_root unit))
        && (has_lean_file
           || Option.is_some !Oxcaml_flags.lean_library
           || Option.is_some !Oxcaml_flags.lean_dir
           || Sys.file_exists lean_lib)
      in
      let reads_lean_lib = has_lean_file || adds_lean_lib in
      let check_lean_lib () =
        match !Oxcaml_flags.lean_library with
        | None -> Lean_directory.check_owned lean_lib
        | Some library ->
            Lean_directory.check_library library;
            Lean_records.check_versions ~dir:library
              ~export:(Lean_command.export_directory ())
              ~record:false
      in
      if reads_lean_lib then check_lean_lib ();
      (* A unit compiled from Lean is linked with the runtime that it was
         compiled with. The runtime of the link is the one that the command
         gives or, if it gives none, the archive that the driver adds, which
         the linker takes from the load path. The digest of Lean_from_lcnf
         that each unit compiled from Lean imports must be the one that this
         runtime records. A link with another runtime, or with none, could
         otherwise succeed: a unit need not refer to a symbol of the
         runtime. *)
      let runtimes =
        match
          List.concat
            (List.map2
               (fun file library ->
                 if gives_runtime ~lib_ext file library then
                   [ (file, Option.bind library Lean_records.archive_marker) ]
                 else [])
               objects libraries)
        with
        | _ :: _ as given -> given
        | [] ->
            List.map
              (fun archive ->
                (archive, Lean_records.read_archive_marker archive))
              (Option.to_list (Lean_records.default_runtime_archive ~lib_ext))
      in
      let check_runtime file crc =
        match runtimes with
        | [] -> raise (Error (No_runtime file))
        | _ :: _ ->
            List.iter
              (fun (runtime, marker) ->
                if not (Option.equal String.equal marker crc) then
                  raise (Error (Other_runtime { file; runtime })))
              runtimes
      in
      List.iter2
        (fun (_, unit) unit_file ->
          match (unit, unit_file) with
          | Some (file, _, _), Some { runtime = Some _ as runtime; _ } ->
              check_runtime file runtime
          | Some _, (Some { runtime = None; _ } | None) | None, (Some _ | None)
            ->
              ())
        found unit_files;
      List.iter2
        (fun file library ->
          match library with
          | Some (info : Cmx_format.library_infos)
            when not (gives_runtime ~lib_ext file library) ->
              Array.iter
                (fun import ->
                  if is_marker ~markers import then
                    check_runtime file (lean_from_lcnf_crc [ import ]))
                info.lib_imports_cmi
          | Some _ | None -> ())
        objects libraries;
      List.iter Lean_paths.add_include_directory
        ((if reads_lean_lib then [ lean_lib ] else [])
        @ Lean_paths.runtime_include_dirs);
      check_unit_versions ~obj_ext objects;
      (match !Oxcaml_flags.lean_task_fibers with
      | Set true | Default -> set_task_fibers ()
      | Set false -> ());
      warn_about_mains_not_run found;
      (* The libraries that the driver adds, each with the number of the
         files of [objects] that come before it. The libraries are in the
         order in which they must be linked: each can refer to those before
         it. A library that the driver adds therefore comes after the
         libraries before it in this order that the command gives. If the
         command gives none of them, it comes first, so that OxCaml code
         before the first unit compiled from Lean can use it too. *)
      let added =
        let rec place before = function
          | [] -> []
          | (_, Some given) :: libraries ->
              place (Int.max before (given + 1)) libraries
          | (library, None) :: libraries ->
              (before, library) :: place before libraries
        in
        place 0
          ([
             ( unix,
               position unix ~is_unit:(fun (unit, _) ->
                   String.equal unit "Unix") );
             ( runtime,
               position runtime ~is_unit:(fun (unit, _) ->
                   String.equal unit runtime_unit) );
           ]
          @ if adds_lean_lib then [ (lean_lib_archive, None) ] else [])
      in
      let added_before index =
        List.filter_map
          (fun (before, library) ->
            if Int.equal before index then Some library else None)
          added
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
      (* The linker searches the directories added above. *)
      Compmisc.init_path ();
      List.concat
        (List.mapi (fun index file -> added_before index @ [ file ]) objects)
      @ added_before (List.length objects)
      @ entry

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
         way, and is not found: add an entry for it."
        file found name
  | Other_compilation { file; other_file; unit } ->
      Format_doc.fprintf ppf
        "Cannot link %s with %s: %s was compiled against another compilation \
         of the Lean module of unit %s than the one that produced %s. Lean \
         inlined code of the module that it read, so the two do not form one \
         program. Link the files of the compilation that %s was compiled \
         against, or compile %s again."
        file other_file file unit other_file file file
  | Two_compilations { file; other_file; unit } ->
      Format_doc.fprintf ppf
        "Cannot link %s with %s: they were compiled against two compilations \
         of the Lean module of unit %s. Lean inlined code of the module into \
         them, so the two do not form one program. Compile again the one that \
         was compiled against the earlier compilation of the module."
        other_file file unit
  | No_compilation { file; record; unit } ->
      Format_doc.fprintf ppf
        "Cannot link %s: %s, the record of the Lean module of unit %s, does \
         not identify its compilation. It was written by another version of \
         the compiler: compile the module again."
        file record unit
  | No_runtime file ->
      Format_doc.fprintf ppf
        "Cannot link %s: it was compiled from Lean, and the link has no Lean \
         runtime. The archive of the runtime is neither given, nor in the \
         search path, nor installed with this compiler."
        file
  | Unknown_lean_unit file ->
      Format_doc.fprintf ppf
        "Cannot link %s: it imports an interface Lean_from_lcnf, as every unit \
         compiled from Lean does. That interface is neither that of a module \
         Lean_from_lcnf that the link is given, nor that of a Lean runtime \
         that the link knows. If the file was compiled from Lean, the link \
         finds neither the record of the unit nor the Lean runtime that it was \
         compiled with: compile the module again."
        file
  | Other_runtime { file; runtime } ->
      Format_doc.fprintf ppf
        "Cannot link %s: it was compiled from Lean with another Lean runtime \
         than %s, which this link uses. The digests of their interface \
         Lean_from_lcnf differ. Compile it again with this compiler, or link \
         the runtime that it was compiled with."
        file runtime

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc

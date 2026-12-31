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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

let ( / ) = Filename.concat

type error =
  | Version_mismatch of {
      dir : string;
      found : string list;
      expected : string list;
    }
  | Library_version_mismatch of string
  | Export_version_mismatch of string
  | Invalid_main_word of {
      file : string;
      word : string;
      set : string;
      unset : string;
    }
  | Invalid_main of { file : string; words : string list }
  | Missing_main of string
  | Malformed_main of string
  | Same_unit of {
      file : string;
      name : string;
      other : string;
      unit : string;
      mli : string;
    }
  | Not_generated of { mli : string; header : string }
  | Hand_written_interface of { file : string; mli : string; cmi : string }
  | Unreadable_runtime_archive of string
  | Runtime_archive_without_marker of string
  | Foreign_lean_from_lcnf of { file : string; found : string }
  | Missing_unit_file of {
      unit : string;
      name : string;
      listed : string option;
      search : string list;
    }
  | No_files_record of { file : string; unit : string; deps : string }
  | Other_compilation of {
      file : string;
      unit : string;
      extension : string;
      found : string;
      deps : string;
    }
  | Changed_during_command of { file : string; changed : string }
  | Stale_needed of {
      file : string;
      unit : string;
      needed : string;
      deps : string;
    }
  | Unit_file_changed of {
      file : string;
      unit : string;
      changed : string;
      missing : bool;
      record : string;
    }
  | Record_of_other_version of { file : string; unit : string; record : string }

exception Error of error

(* Whether [file] exists and is not a generated interface, which starts with
   the line [header]. *)
let is_hand_written file ~header =
  Sys.file_exists file
  && not
       (In_channel.with_open_bin file (fun channel ->
            match In_channel.input_line channel with
            | Some first -> String.equal first header
            | None -> false))

let ext_lcnf = ".lcnf"
let ext_deps = ".lean-deps"
let ext_main = ".lean-main"
let ext_loaded = ".lean-loaded"
let ext_record = ".lean-user"
let ext_unit_record = ".lean-unit"
let lean_from_lcnf = Compilation_unit.Name.of_string "Lean_from_lcnf"
let lean_from_lcnf_cmi = "lean_from_lcnf.cmi"

let find_lean_from_lcnf imports =
  List.find_opt
    (fun import ->
      Compilation_unit.Name.equal (Import_info.name import) lean_from_lcnf)
    imports

let import_lean_from_lcnf () =
  match Env.crc_of_unit lean_from_lcnf with
  | (_ : Digest.t) -> true
  | exception Not_found -> false

(* The digest of the first of [files] that is in one of [dirs]. *)
let digest_found ~dirs files =
  match
    List.find_map
      (fun dir ->
        List.find_map
          (fun file ->
            let path = dir / file in
            if Sys.file_exists path then Some path else None)
          files)
      dirs
  with
  | Some path -> Digest.to_hex (Digest.file path)
  | None -> "none"

(* The digest of the compiler's executable. Two builds of the compiler can
   translate Lean code differently, in which case the units that one produces
   cannot be linked with those of the other. *)
let compiler_digest =
  lazy
    (match Digest.file Sys.executable_name with
    | digest -> Digest.to_hex digest
    | exception Sys_error _ -> "unknown")

(* The versions of the format of [.cmx] files, of the compiler, of the Lean
   runtime and of the exporter. *)
let tool_versions ~export =
  [
    "cmx-format " ^ Config.cmx_magic_number;
    "compiler " ^ Lazy.force compiler_digest;
    "runtime "
    ^ digest_found
        ~dirs:
          (Lean_paths.include_directories ()
          @ [
              Misc.expand_directory Config.standard_library
                Lean_paths.runtime_dir;
            ])
        [ Lean_paths.runtime_archive ^ Config.ext_lib ];
    "exporter "
    ^ Digest.to_hex
        (Digest.string
           (String.concat ""
              (List.map
                 (fun file -> Digest.file (export / file))
                 Lean_command.exporter_files)));
  ]

let lean_version_prefix = "lean "

(* The version of Lean, as Lean prints it. *)
let lean_versions () =
  let found = Lean_paths.temporary "VERSION" in
  Lean_command.run_lean ~what:"Asking Lean its version" ~path:[] ~stdout:found
    [ "--version" ];
  let lines = Lean_paths.read_lines found in
  Lean_needed_version.check lines;
  List.map (fun line -> lean_version_prefix ^ line) lines

let version_file = "VERSION"

let check_versions ~dir ~export ~record =
  let lean = lean_versions () in
  let versions = tool_versions ~export @ lean in
  let recorded = dir / version_file in
  if record && not (Sys.file_exists recorded) then
    Lean_paths.write_lines recorded versions
  else
    let found = Lean_paths.read_lines recorded in
    if not (List.equal String.equal found versions) then
      if record then
        raise (Error (Version_mismatch { dir; found; expected = versions }))
      else raise (Error (Library_version_mismatch dir))

let check_export_versions ~dir ~export ~lean =
  let recorded = Lean_paths.read_lines (dir / version_file) in
  let found, expected =
    if lean then (recorded, tool_versions ~export @ lean_versions ())
    else
      ( List.filter
          (fun line ->
            not (String.starts_with ~prefix:lean_version_prefix line))
          recorded,
        tool_versions ~export )
  in
  if not (List.equal String.equal found expected) then
    raise (Error (Export_version_mismatch dir))

(* The files generated by the exporter for a unit, [UNIT.lean-deps] and
   [UNIT.lcnf], are looked up in a list of directories. Without
   -lean-library, this is the Lean directory. With -lean-library, it is the
   directory of the output, the directories of the load path (see
   [include_directories]), then the library. In each directory, the name of
   the file can have either spelling (see [Lean_paths.unit_file]). *)
let find ~search unit extension =
  List.find_map (fun dir -> Lean_paths.unit_file ~dir unit extension) search

(* Fails because the file of [unit] with the given extension is in none of
   the directories [search]. *)
let missing_unit_file ~search unit extension =
  let name = unit ^ extension in
  (* A manifest can list a file that does not exist. *)
  let listed =
    List.find_map
      (fun name ->
        match Load_path.find name with
        | path -> if Sys.file_exists path then None else Some path
        | exception Not_found -> None)
      [ name; String.uncapitalize_ascii name ]
  in
  raise (Error (Missing_unit_file { unit; name; listed; search }))

(* The exporter writes both files for every unit, so a file that is not
   found is an error. If the file were read as empty, the unit would appear
   to have no dependencies and no initialisers. *)
let read_unit_file ~search unit extension =
  match find ~search unit extension with
  | Some file -> Lean_paths.read_lines file
  | None -> missing_unit_file ~search unit extension

(* The names of the modules that the lines of a [.lean-deps] file list. The
   list ends at the first line that starts with a parenthesis, where the
   sections of the file start (see [recorded_digests]). The file of a unit
   without dependencies contains an empty line. *)
let rec module_names = function
  | [] -> []
  | line :: lines ->
      if String.starts_with ~prefix:"(" line then []
      else if String.equal line "" then module_names lines
      else line :: module_names lines

(* The section [interface] of the file is the description of the interface of
   the unit (see [Lcnf_interface]). *)
let description_file ~search unit = find ~search unit ext_deps

let dependencies ~search unit =
  List.map Lean_paths.unit_of_module
    (module_names (read_unit_file ~search unit ext_deps))

(* Whether the unit has its own initialisers to run. Lean runs the initialisers
   of every module imported by a program, so such a unit must be linked even if
   no code refers to it. *)
let has_initialisers lines =
  List.exists
    (fun line ->
      String.starts_with ~prefix:"(init-order" line && String.contains line '"')
    lines

type main = { arguments : bool; exit_code : bool }

let arguments main = main.arguments
let exit_code main = main.exit_code

let main_of_words ~file words =
  let flag word ~set ~unset =
    if String.equal word set then true
    else if String.equal word unset then false
    else raise (Error (Invalid_main_word { file; word; set; unset }))
  in
  match words with
  | [ "none" ] -> None
  | [ arguments; exit_code ] ->
      Some
        {
          arguments = flag arguments ~set:"args" ~unset:"no-args";
          exit_code = flag exit_code ~set:"exit-code" ~unset:"no-exit-code";
        }
  | _ -> raise (Error (Invalid_main { file; words }))

let words_of_main = function
  | None -> "none"
  | Some { arguments; exit_code } ->
      (if arguments then "args" else "no-args")
      ^ if exit_code then " exit-code" else " no-exit-code"

let read_main file =
  match Lean_paths.read_lines file with
  | [ line ] -> main_of_words ~file (String.split_on_char ' ' line)
  | [] when not (Sys.file_exists file) -> raise (Error (Missing_main file))
  | _ -> raise (Error (Malformed_main file))

let digest file = Digest.to_hex (Digest.file file)
let digest_if_exists file = if Sys.file_exists file then digest file else "none"

(* The extensions of the files that Lean reads for an imported module. They
   follow the path of the module. *)
let module_extensions = Lean_paths.ext_olean :: Lean_paths.module_extensions

(* The lines of dependencies of a [.lean-deps] file are followed by sections.
   A section is an s-expression: a list whose first element is an atom, which
   names the section. The section [digests] is added by the driver. Its
   element [(version VERSION)] has [record_version]. Each of its other
   elements is a list of the extension of a file and of the digest of that
   file, or [none] for a file that the compilation did not write. *)
let digests_section = "digests"
let record_version = "5"

(* The key of the version in the section [digests]. It is not the extension
   of a file. *)
let version_key = "version"

(* The section [needs] is added by the driver too. Each of its elements is a
   list of the name of a unit of the user's modules and of the digest of the
   [.lean-deps] file of that unit, for the compilation against which the unit
   of the file was compiled. *)
let needs_section = "needs"

let section_text name entries =
  String.concat "\n"
    (("(" ^ name)
    :: List.map
         (fun (key, value) -> Printf.sprintf " (%s %s)" key value)
         entries)
  ^ ")\n"

let module_digests ~components ~output_prefix =
  let module_path =
    List.fold_left ( / ) (Filename.dirname output_prefix) components
  in
  List.map
    (fun extension -> (extension, digest_if_exists (module_path ^ extension)))
    module_extensions

let record_files ~file ~components ~output_prefix ~obj_ext ~exported_deps
    ~written ~needed =
  let module_path =
    List.fold_left ( / ) (Filename.dirname output_prefix) components
  in
  (* Another command that compiles the same module can have replaced a file
     that this command wrote. The record would then describe files of two
     compilations. *)
  List.iter
    (fun (extension, written) ->
      let path =
        if List.exists (String.equal extension) module_extensions then
          module_path ^ extension
        else output_prefix ^ extension
      in
      if not (String.equal written (digest_if_exists path)) then
        raise (Error (Changed_during_command { file; changed = path })))
    written;
  let digests =
    ((version_key, record_version) :: written)
    @ List.map
        (fun extension -> (extension, digest (output_prefix ^ extension)))
        [ ".cmi"; obj_ext ]
  in
  let contents = In_channel.with_open_bin exported_deps In_channel.input_all in
  let contents =
    contents
    ^ (if String.ends_with ~suffix:"\n" contents then "" else "\n")
    ^ section_text needs_section needed
    ^ section_text digests_section digests
  in
  Misc.output_to_file_via_temporary (output_prefix ^ ext_deps) (fun _ out ->
      Out_channel.output_string out contents);
  Digest.to_hex (Digest.string contents)

(* The sections of a [.lean-deps] file. *)
let sections deps =
  let contents = In_channel.with_open_bin deps In_channel.input_all in
  let rec sections_from position =
    if position >= String.length contents then None
    else if Char.equal contents.[position] '(' then Some position
    else
      Option.bind (String.index_from_opt contents position '\n') (fun newline ->
          sections_from (newline + 1))
  in
  match sections_from 0 with
  | None -> []
  | Some start -> (
      let length = String.length contents - start in
      try Lcnf_sexp.parse (String.sub contents start length)
      with Lcnf_sexp.Error _ -> [])

(* The section named [name] among [sections], as the pairs of atoms that are
   its elements. The other sections are skipped. *)
let section_pairs name sections =
  List.find_map
    (fun (section : Lcnf_sexp.t) ->
      match section.form with
      | List ({ form = Atom found; _ } :: entries) when String.equal found name
        ->
          Some
            (List.filter_map
               (fun (entry : Lcnf_sexp.t) ->
                 match entry.form with
                 | List [ { form = Atom key; _ }; { form = Atom value; _ } ] ->
                     Some (key, value)
                 | Atom _ | String _ | List _ -> None)
               entries)
      | Atom _ | String _ | List _ -> None)
    sections

(* The path at which Lean looks for the files of a module, without their
   extensions (see [Lean_paths.has_root]). *)
let module_path ~search components =
  let has_root dir =
    match components with
    | [] -> false
    | root :: _ -> Lean_paths.has_root ~dir root
  in
  Option.map
    (fun dir -> List.fold_left ( / ) dir components)
    (List.find_opt has_root search)

type stamps = (string * string, string) Hashtbl.t

(* The key of a [.lean-deps] file in the table: its directory, and its name
   with a lower-case first letter. A file system that ignores case lists a
   file under one spelling, and [Lean_paths.unit_file] can return the
   other. *)
let stamp_key ~dir name = (dir, String.uncapitalize_ascii name)

(* The command does not know, before Lean runs, which of these files it will
   rely on. A file that cannot be read has no digest. This is only an error
   if the command then relies on the file: another command can be compiling
   a module that this one does not need, and removes that file as it
   starts. A directory that the search path lists twice, as the directory
   of the output and that of an option [-I] often are, is read once. *)
let dependency_stamps ~search ~is_library =
  let stamps = Hashtbl.create 64 in
  List.iter
    (fun dir ->
      if not (is_library dir) then
        Array.iter
          (fun name ->
            let path = dir / name in
            if Filename.check_suffix name ext_deps then
              match digest path with
              | stamp -> Hashtbl.replace stamps (stamp_key ~dir name) stamp
              | exception Sys_error _ -> ())
          (try Sys.readdir dir with Sys_error _ -> [||]))
    (List.sort_uniq String.compare search);
  stamps

let check_unchanged ~file ~shown inputs =
  List.iter
    (fun (path, read) ->
      if not (String.equal read (digest_if_exists path)) then
        raise (Error (Changed_during_command { file; changed = shown path })))
    inputs

let check_imported_units ~file ~search ~is_library ~obj_ext ~shown ~stamps
    ~loaded unit =
  Compmisc.init_path ();
  let seen = Hashtbl.create 16 in
  let checked = ref [] in
  let inputs = ref [] in
  let expectations = ref [] in
  let rec visit name =
    let components = Lean_paths.components_of_module name in
    let unit = Lean_paths.unit_of_components components in
    if not (Hashtbl.mem seen unit) then (
      Hashtbl.add seen unit ();
      let deps =
        List.find_map
          (fun dir ->
            Option.map
              (fun deps -> (dir, deps))
              (Lean_paths.unit_file ~dir unit ext_deps))
          search
      in
      match deps with
      | None -> missing_unit_file ~search unit ext_deps
      | Some (dir, _) when is_library dir -> ()
      | Some (dir, deps) ->
          (* The [.lean-deps] file of a unit is removed when a compilation of
             its module starts, and written again when it ends. A file that
             is as it was before Lean ran shows that the module was not
             compiled in the meantime. *)
          let stamp =
            let key = stamp_key ~dir (Filename.basename deps) in
            match Hashtbl.find_opt stamps key with
            | Some stamp when String.equal stamp (digest_if_exists deps) ->
                stamp
            | Some _ | None ->
                let changed = shown deps in
                raise (Error (Changed_during_command { file; changed }))
          in
          inputs := (deps, stamp) :: !inputs;
          let no_record () =
            raise (Error (No_files_record { file; unit; deps = shown deps }))
          in
          let sections = sections deps in
          let section name =
            match section_pairs name sections with
            | Some pairs -> pairs
            | None -> no_record ()
          in
          let record = section digests_section in
          (* The file of an earlier compiler has no version, or another one.
             The types in its description, and in the interface compiled
             from it, can have another meaning. *)
          (match List.assoc_opt version_key record with
          | Some version when String.equal version record_version -> ()
          | Some _ | None ->
              let record = shown deps in
              raise (Error (Record_of_other_version { file; unit; record })));
          expectations := (unit, deps, section needs_section) :: !expectations;
          let check extension found =
            match List.assoc_opt extension record with
            | None -> no_record ()
            | Some recorded ->
                if not (String.equal recorded (digest_if_exists found)) then
                  raise
                    (Error
                       (Other_compilation
                          {
                            file;
                            unit;
                            extension;
                            found = shown found;
                            deps = shown deps;
                          }));
                inputs := (found, recorded) :: !inputs
          in
          (* Lean has read the [.olean] file of the module, so one of the
             directories has its root. Lean does not read a file beside the
             [.olean] file that does not exist. *)
          let module_path =
            Option.value
              (module_path ~search components)
              ~default:(String.concat "/" components)
          in
          check Lean_paths.ext_olean (module_path ^ Lean_paths.ext_olean);
          List.iter
            (fun extension ->
              let found = module_path ^ extension in
              if Sys.file_exists found then check extension found)
            Lean_paths.module_extensions;
          (match find ~search unit ext_lcnf with
          | Some lcnf -> check ext_lcnf lcnf
          | None -> missing_unit_file ~search unit ext_lcnf);
          (* OxCaml does not read a file that it does not find. *)
          List.iter
            (fun extension ->
              match Load_path.find_normalized (unit ^ extension) with
              | found -> check extension found
              | exception Not_found -> ())
            [ ".cmi"; obj_ext ];
          checked := (unit, stamp) :: !checked;
          List.iter visit (module_names (Lean_paths.read_lines deps)))
  in
  List.iter visit (module_names (read_unit_file ~search unit ext_deps));
  (* Lean can inline all the code of a module that the unit uses. No
     [.lean-deps] file then names the module, although the unit contains
     code of the [.olean] file that Lean read. *)
  List.iter visit (module_names loaded);
  (* Lean inlines code of a module into the modules that import it, and
     that code can itself contain code of a third module. Each unit that the
     command reads must therefore have been compiled against the compilation
     that the command reads of every other unit. A unit that such a unit
     needs, and that the command does not read itself, is needed by the unit
     being compiled as well. *)
  let compilations = Hashtbl.create 16 in
  List.iter
    (fun (unit, compilation) -> Hashtbl.replace compilations unit compilation)
    !checked;
  List.iter
    (fun (unit, deps, needs) ->
      List.iter
        (fun (needed, compilation) ->
          match Hashtbl.find_opt compilations needed with
          | Some read ->
              if not (String.equal read compilation) then
                let deps = shown deps in
                raise (Error (Stale_needed { file; unit; needed; deps }))
          | None ->
              Hashtbl.replace compilations needed compilation;
              checked := (needed, compilation) :: !checked)
        needs)
    (List.rev !expectations);
  (List.rev !checked, !inputs)

let clear_record file = Lean_paths.write_lines file []

let compilation_lines ~compilation needed =
  String.concat " " [ "compilation"; record_version; compilation ]
  :: List.map
       (fun (unit, compilation) ->
         String.concat " " [ "needs"; unit; compilation ])
       needed

(* The lines of a record that follow its first three. *)
let read_compilation_lines record =
  match List.map (String.split_on_char ' ') (Lean_paths.read_lines record) with
  | _ :: _ :: _ :: lines -> lines
  | [] | [ _ ] | [ _; _ ] -> []

let recorded_compilation lines =
  List.find_map
    (function
      | [ "compilation"; version; digest ]
        when String.equal version record_version ->
          Some digest
      | _ -> None)
    lines

(* The files that a compilation with a Lean directory writes into that
   directory for a unit, as paths relative to the directory: the files that
   Lean writes for the module, and those that the exporter and the driver
   write for the unit. Lean, the exporter and the driver read them for a
   module that imports the module. *)
let directory_files ~components unit =
  List.map
    (fun extension -> String.concat Filename.dir_sep components ^ extension)
    module_extensions
  @ List.map (fun extension -> unit ^ extension) [ ext_lcnf; ext_deps; ".mli" ]

(* The digest that identifies a compilation with a Lean directory: that of
   the lines [files] of its record, and of the digests of the files [cmi]
   and [cmx] of the unit. *)
let compilation_of_files files ~cmi ~cmx =
  Digest.to_hex
    (Digest.string
       (String.concat "\n"
          (files @ [ "cmi " ^ digest cmi; "cmx " ^ digest cmx ])))

let directory_lines ~dir ~components ~output_prefix ~obj_ext unit needed =
  let files =
    List.map
      (fun name ->
        String.concat " " [ "file"; name; digest_if_exists (dir / name) ])
      (directory_files ~components unit)
  in
  let compilation =
    compilation_of_files files ~cmi:(output_prefix ^ ".cmi")
      ~cmx:(output_prefix ^ obj_ext)
  in
  compilation_lines ~compilation needed @ files

let directory_compilation ~dir ~cmi ~cmx unit =
  let files =
    List.filter_map
      (function
        | "file" :: _ as words -> Some (String.concat " " words) | _ -> None)
      (read_compilation_lines (dir / (unit ^ ext_record)))
  in
  compilation_of_files files ~cmi ~cmx

let check_directory_unit ~file ~dir unit =
  let record = dir / (unit ^ ext_record) in
  let lines = read_compilation_lines record in
  let compilation =
    match recorded_compilation lines with
    | Some compilation -> compilation
    | None -> raise (Error (Record_of_other_version { file; unit; record }))
  in
  List.iter
    (function
      | [ "file"; name; recorded ] ->
          let changed = dir / name in
          if not (String.equal recorded (digest_if_exists changed)) then
            let missing = not (Sys.file_exists changed) in
            raise
              (Error
                 (Unit_file_changed { file; unit; changed; missing; record }))
      | [ "needs"; needed; expected ] ->
          let found =
            recorded_compilation
              (read_compilation_lines (dir / (needed ^ ext_record)))
          in
          if not (Option.equal String.equal found (Some expected)) then
            raise (Error (Stale_needed { file; unit; needed; deps = record }))
      | _ -> ())
    lines;
  compilation

let write_record file ~output_prefix ~obj_ext ~compilation main =
  Lean_paths.write_lines file
    ([
       "cmx " ^ digest (output_prefix ^ obj_ext);
       "object " ^ digest (output_prefix ^ Config.ext_obj);
       "main " ^ words_of_main main;
     ]
    @ compilation)

let unit_record ~exported ~cmi ~cmx ~object_file unit =
  let source =
    Digest.string
      (String.concat ""
         (List.map
            (fun file -> Digest.file (exported / file))
            [ version_file; unit ^ ext_lcnf; unit ^ ".mli" ]))
  in
  [
    "export " ^ Digest.to_hex source;
    "cmi " ^ digest cmi;
    "cmx " ^ digest cmx;
    "object " ^ digest object_file;
  ]

let initialised_imports ~search =
  let initialised = Hashtbl.create 16 in
  let has_initialisers unit =
    match Hashtbl.find_opt initialised unit with
    | Some result -> result
    | None ->
        let result = has_initialisers (read_unit_file ~search unit ext_lcnf) in
        Hashtbl.add initialised unit result;
        result
  in
  fun unit ->
    let seen = Hashtbl.create 16 in
    let listed = Hashtbl.create 16 in
    let rec visit found unit =
      if Hashtbl.mem seen unit then found
      else (
        Hashtbl.add seen unit ();
        List.fold_left
          (fun found import ->
            let found = visit found import in
            if has_initialisers import && not (Hashtbl.mem listed import) then (
              Hashtbl.add listed import ();
              import :: found)
            else found)
          found
          (dependencies ~search unit))
    in
    List.filter (fun import -> not (String.equal import unit)) (visit [] unit)

(* The first line of the interface that the driver generates for a module
   (see [header] in lean_interface.ml) is the name of the module between
   these two strings. *)
let interface_header_start = "(* The Lean module "
let interface_header_end = ": interface generated by ocamlopt. Do not edit. *)"

let interface_header components =
  let name =
    String.map
      (function '"' | '*' | '{' -> '?' | c -> c)
      (String.concat "." components)
  in
  interface_header_start ^ name ^ interface_header_end

let check_generated mli ~file ~unit ~components =
  let header = interface_header components in
  if is_hand_written mli ~header then
    let first =
      In_channel.with_open_bin mli In_channel.input_line
      |> Option.value ~default:""
    in
    let start = String.length interface_header_start in
    let length =
      String.length first - start - String.length interface_header_end
    in
    if
      length > 0
      && String.starts_with ~prefix:interface_header_start first
      && String.ends_with ~suffix:interface_header_end first
    then
      let other = String.sub first start length in
      raise
        (Error
           (Same_unit
              { file; name = String.concat "." components; other; unit; mli }))
    else raise (Error (Not_generated { mli; header }))

let check_no_interface ~file ~components ~output_prefix =
  List.iter
    (fun mli ->
      if is_hand_written mli ~header:(interface_header components) then
        let cmi = output_prefix ^ ".cmi" in
        raise (Error (Hand_written_interface { file; mli; cmi })))
    (List.sort_uniq String.compare
       [ Filename.remove_extension file ^ ".mli"; output_prefix ^ ".mli" ])

(* The archive of the runtime records the digest of the interface of each of
   its units, as every unit imports its own interface. The digest is
   therefore known wherever the linker can read the archive, including where
   a manifest names the archive and no interface is beside it. *)
let archive_marker (info : Cmx_format.library_infos) =
  Option.bind
    (find_lean_from_lcnf (Array.to_list info.lib_imports_cmi))
    Import_info.crc

let installed_runtime_archive ~lib_ext =
  Misc.expand_directory Config.standard_library Lean_paths.runtime_dir
  / (Lean_paths.runtime_archive ^ lib_ext)

let default_runtime_archive ~lib_ext =
  let archive = Lean_paths.runtime_archive ^ lib_ext in
  let installed = installed_runtime_archive ~lib_ext in
  (* The driver adds the directory of the installed runtime after the visible
     directories of the command. The linker therefore takes the archive from
     the visible part of the load path, then from that directory, then from
     the hidden part. The hidden part is only searched in the last case, as
     the search can read a manifest that the link does not otherwise read. *)
  let is_visible =
    List.exists (String.equal archive) (Load_path.get_visible ()).basenames
    || List.exists
         (fun (dir : Clflags.include_dir) ->
           Sys.file_exists (dir.path / archive))
         (Load_path.get_paths ()).visible
  in
  if (not is_visible) && Sys.file_exists installed then Some installed
  else
    match Load_path.find archive with
    | found -> Some found
    | exception Not_found -> None

let read_archive_marker archive =
  match Compilenv.read_library_info archive with
  | info -> archive_marker info
  | exception (Compilenv.Error _ | Sys_error _) -> None

let runtime_marker_crc ~lib_ext =
  match default_runtime_archive ~lib_ext with
  | None -> None
  | Some archive -> (
      match Compilenv.read_library_info archive with
      | info -> (
          match archive_marker info with
          | Some crc -> Some crc
          | None -> raise (Error (Runtime_archive_without_marker archive)))
      | exception (Compilenv.Error _ | Sys_error _) ->
          raise (Error (Unreadable_runtime_archive archive)))

let check_marker ~file ~output_prefix ~obj_ext ~lib_ext =
  let imported =
    match Compilenv.read_unit_info (output_prefix ^ obj_ext) with
    | info, _ ->
        Option.bind
          (find_lean_from_lcnf info.Cmx_format.ui_imports_cmi)
          Import_info.crc
    | exception (Compilenv.Error _ | Sys_error _) -> None
  in
  match (imported, runtime_marker_crc ~lib_ext) with
  | Some crc, Some runtime when String.equal crc runtime -> ()
  | _ ->
      let found =
        try Load_path.find_normalized lean_from_lcnf_cmi
        with Not_found -> "the search path"
      in
      raise (Error (Foreign_lean_from_lcnf { file; found }))

let report_error_doc ppf = function
  | Version_mismatch { dir; found; expected } ->
      let indent = List.map (fun line -> "    " ^ line) in
      Format_doc.pp_print_string ppf
        (String.concat "\n"
           ([
              Printf.sprintf
                "%s/VERSION records a version of Lean, of the Lean runtime, of \
                 the exporter, of the compiler or of the .cmx format that \
                 differs from the one used by this compiler."
                dir;
              "  Found:";
            ]
           @ indent found @ [ "  Expected:" ] @ indent expected
           @ [
               Printf.sprintf
                 "Remove %s, or name another directory with -lean-dir." dir;
             ]))
  | Library_version_mismatch dir ->
      Format_doc.fprintf ppf
        "The Lean library %s was built with a version of Lean, of the Lean \
         runtime, of the exporter, of the compiler or of the .cmx format that \
         differs from the one used by this compiler (see %s/VERSION): build it \
         again with -lean-make-library."
        dir dir
  | Export_version_mismatch dir ->
      Format_doc.fprintf ppf
        "The export %s was made with a version of Lean, of the Lean runtime, \
         of the exporter, of the compiler or of the .cmx format that differs \
         from the one used by this compiler (see %s/VERSION): make it again \
         with -lean-export-library."
        dir dir
  | Invalid_main_word { file; word; set; unset } ->
      Format_doc.fprintf ppf "%s: %s is neither %s nor %s" file word set unset
  | Invalid_main { file; words } ->
      Format_doc.fprintf ppf
        "%s: %S does not describe how to run main (expected none, or args or \
         no-args followed by exit-code or no-exit-code)"
        file (String.concat " " words)
  | Missing_main file ->
      Format_doc.fprintf ppf
        "%s is missing: the Lean exporter writes it for each module" file
  | Malformed_main file ->
      Format_doc.fprintf ppf
        "%s: expected a single line, as written by the Lean exporter" file
  | Same_unit { file; name; other; unit; mli } ->
      Format_doc.fprintf ppf
        "%s: the Lean modules %s and %s both map to the OxCaml unit %s, and %s \
         is the interface generated for %s: rename one of the modules. If the \
         module %s no longer exists, remove %s."
        file name other unit mli other other mli
  | Not_generated { mli; header } ->
      Format_doc.fprintf ppf
        "%s was not generated by ocamlopt (its first line is not %S), but \
         ocamlopt would overwrite it: move it out of the Lean directory"
        mli header
  | Hand_written_interface { file; mli; cmi } ->
      Format_doc.fprintf ppf
        "%s: there is an interface %s for this Lean module. ocamlopt generates \
         the interface of a Lean module from the Lean code, and does not yet \
         check a hand-written interface against it: it would ignore %s and \
         replace %s. Remove or rename %s."
        file mli mli cmi mli
  | Unreadable_runtime_archive archive ->
      Format_doc.fprintf ppf
        "The Lean runtime archive %s cannot be read. It records the digest of \
         the interface Lean_from_lcnf, which identifies the units compiled \
         from Lean: install the runtime again."
        archive
  | Runtime_archive_without_marker archive ->
      Format_doc.fprintf ppf
        "The archive %s is taken for the Lean runtime, by its name or because \
         it contains the unit Lean_runtime, but it does not record the \
         interface Lean_from_lcnf, whose digest identifies the units compiled \
         from Lean. Remove it from the command or from the search path."
        archive
  | Foreign_lean_from_lcnf { file; found } ->
      Format_doc.fprintf ppf
        "%s: Lean_from_lcnf is a module of the Lean runtime, but a different \
         module of that name was imported (%s). A project must not have a \
         module named Lean_from_lcnf in the search path of a Lean compilation."
        file found
  | No_files_record { file; unit; deps } ->
      Format_doc.fprintf ppf
        "%s: %s, which lists the dependencies of the Lean unit %s, does not \
         record the files that the compilation of the unit wrote. It was \
         written by another version of the compiler, or by a compilation that \
         did not finish: compile the module of the unit again."
        file deps unit
  | Other_compilation { file; unit; extension; found; deps } ->
      Format_doc.fprintf ppf
        "%s: for the Lean unit %s, %s reads %s, which is not the file that the \
         compilation recorded in %s wrote. Lean, the driver and OxCaml must \
         read the files of one compilation of a module: compile the module of \
         the unit again, or search only the directory of that compilation."
        file unit
        (if List.exists (String.equal extension) module_extensions then "Lean"
         else if String.equal extension ext_lcnf then "the driver"
         else "OxCaml")
        found deps
  | Stale_needed { file; unit; needed; deps } ->
      Format_doc.fprintf ppf
        "%s: the Lean unit %s was compiled against another compilation of the \
         Lean module of unit %s than the one that this compilation uses (see \
         %s). A module depends on the compilation of each module that Lean \
         reads for it, by the code that Lean inlines and by the layout of its \
         types, so the modules that a compilation reads must all have been \
         compiled against one compilation of each module. Compile the module \
         of unit %s again."
        file unit needed deps unit
  | Unit_file_changed { file; unit; changed; missing; record } ->
      Format_doc.fprintf ppf
        "%s: %s, a file of the Lean unit %s, is %s (recorded in %s). Compile \
         the module of the unit again."
        file changed unit
        (if missing then "missing: the last compilation of the unit wrote it"
         else "not the file that the last compilation of the unit wrote")
        record
  | Record_of_other_version { file; unit; record } ->
      Format_doc.fprintf ppf
        "%s: %s, the record of the Lean unit %s, does not identify its \
         compilation. It was written by another version of the compiler: \
         compile the module of the unit again."
        file record unit
  | Changed_during_command { file; changed } ->
      Format_doc.fprintf ppf
        "%s: %s changed while the command ran. Another command wrote it: a \
         module must be compiled by one command at a time, and its files must \
         not change while a command that needs the module runs. Run the \
         command again."
        file changed
  | Missing_unit_file { unit; name; listed; search } ->
      Format_doc.fprintf ppf
        "The compilation needs the Lean unit %s, and %s. The exporter writes \
         this file when the module of the unit is compiled."
        unit
        (match listed with
        | Some path ->
            Printf.sprintf
              "%s, which the search path gives for its file %s, does not exist"
              path name
        | None ->
            Printf.sprintf
              "its file %s is in none of the directories searched (%s)" name
              (String.concat ", " search))

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc

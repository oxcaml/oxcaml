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

let fatal fmt =
  Printf.ksprintf
    (fun msg ->
      prerr_endline msg;
      raise (Compenv.Exit_with_status 2))
    fmt

(* The exit status of [command]. The shell exits with status 127 when it
   cannot find the executable, in which case [Ccomp.command] raises
   [Sys_error]. *)
let command_status command =
  match Ccomp.command command with
  | status -> status
  | exception Sys_error _ -> 127

(* Every command that the driver runs is a call to Lean. *)
let lean_not_found ~what =
  fatal
    "%s failed: the Lean executable %s was not found. Install Lean and add it \
     to PATH, or name the executable with -lean."
    what
    !Oxcaml_flags.lean_executable

(* Runs [command], which is described by [what]. If the command fails, the
   failure is reported after the output of the command. *)
let run ~what command =
  match command_status command with
  | 0 -> ()
  | 127 -> lean_not_found ~what
  | status ->
      fatal "%s failed (exit status %d). The command was:\n  %s" what status
        command

let ( / ) = Filename.concat
let quote = Filename.quote

let read_lines file =
  if Sys.file_exists file then
    In_channel.with_open_text file In_channel.input_lines
  else []

(* The file is written under a temporary name, then renamed, so that another
   compiler never reads it incomplete. *)
let write_lines file lines =
  Misc.output_to_file_via_temporary file (fun _ out ->
      List.iter
        (fun line ->
          Out_channel.output_string out line;
          Out_channel.output_char out '\n')
        lines)

(* Another compiler may create the same directory concurrently. *)
let rec make_directory dir =
  if not (Sys.file_exists dir) then (
    make_directory (Filename.dirname dir);
    try Sys.mkdir dir 0o777
    with Sys_error _ when Sys.file_exists dir && Sys.is_directory dir -> ())

(* A directory for files that are only used by this command, such as an entry
   point or the output of the exporter. It contains no subdirectories, and is
   removed when the command exits. *)
let temporary_directory =
  lazy
    (let dir = Filename.temp_dir "ocamlopt-lean" "" in
     at_exit (fun () -> Misc.remove_dir_contents dir);
     dir)

let temporary name = Lazy.force temporary_directory / name

(* The file that marks the directory of [-lean-dir] as one that the driver
   created, or found empty, to hold the files that it generates from Lean.
   The driver writes, replaces and removes files in that directory. Elsewhere
   it only writes the outputs of the units that it is asked to compile. *)
let owner_marker = "MADE-BY-OCAMLOPT"

let owner_text =
  [
    "This directory contains the files that ocamlopt generates when it \
     compiles Lean files (see -lean-dir).";
    "ocamlopt writes, replaces and removes files in this directory. Do not \
     keep other files in it.";
  ]

let is_owned dir = Sys.file_exists (dir / owner_marker)

(* The file that is present in a Lean library once the library is complete.
   The library is never changed afterwards. *)
let complete_marker = "COMPLETE"
let is_library dir = Sys.file_exists (dir / complete_marker)

let not_owned dir =
  fatal
    "The Lean directory %s (named by -lean-dir, by default _lean) is not empty \
     and has no file %s to show that ocamlopt created it. ocamlopt writes, \
     replaces and removes files in that directory, so it does not use a \
     directory that may contain other files. Use -lean-dir to name a directory \
     that does not exist yet or is empty, or remove %s if it only contains \
     files that ocamlopt generated from Lean."
    dir owner_marker dir

(* A library is never changed, so it cannot be used as the directory of
   -lean-dir, to which units are added. *)
let check_not_library dir =
  if is_library dir then
    fatal
      "The Lean directory %s (named by -lean-dir, by default _lean) is a Lean \
       library built by -lean-make-library, and libraries are never changed. \
       Pass it to -lean-library instead, or name another directory with \
       -lean-dir."
      dir

let check_library dir =
  if not (Sys.file_exists dir && Sys.is_directory dir) then
    fatal
      "The Lean library %s (named by -lean-library) does not exist: build it \
       with -lean-make-library %s -lean-modules M1,M2,..."
      dir dir
  else if not (is_library dir) then
    fatal
      "%s (named by -lean-library) is not a complete Lean library: it has no \
       file %s, which -lean-make-library writes last. If it is a Lean \
       directory, pass it to -lean-dir instead. Otherwise, remove it and build \
       it again with -lean-make-library %s -lean-modules M1,M2,..."
      dir complete_marker dir

(** Creates [dir], the directory of [-lean-dir], or checks that it can be used
    for that purpose. It must have been created by the driver, or be empty. *)
let claim_directory dir =
  if not (Sys.file_exists dir) then (
    let parent = Filename.dirname dir in
    make_directory parent;
    (* The directory is created with the marker already in it, so that a
       concurrent compiler never sees it without the marker. *)
    let temporary =
      Filename.temp_dir ~temp_dir:parent ~perms:0o777 (Filename.basename dir)
        ".new"
    in
    write_lines (temporary / owner_marker) owner_text;
    try Sys.rename temporary dir
    with Sys_error _ ->
      (* Another compiler created it first. *)
      Sys.remove (temporary / owner_marker);
      Sys.rmdir temporary);
  if not (Sys.is_directory dir) then
    fatal "The Lean directory %s (named by -lean-dir) is not a directory" dir
  else if is_owned dir then check_not_library dir
  else if Array.length (Sys.readdir dir) = 0 then
    write_lines (dir / owner_marker) owner_text
  else not_owned dir

(** Whether [file] exists and was not generated by the exporter, whose output
    starts with the line [header]. *)
let is_hand_written file ~header =
  Sys.file_exists file
  && not
       (In_channel.with_open_bin file (fun channel ->
            match In_channel.input_line channel with
            | Some first -> String.equal first header
            | None -> false))

(* The components of a path after it is made absolute. Each [.] is dropped,
   and each [..] removes the component before it. *)
let path_components path =
  let path = if Filename.is_relative path then Sys.getcwd () / path else path in
  List.rev
    (List.fold_left
       (fun components component ->
         match (component, components) with
         | ("" | "."), _ -> components
         | "..", [] -> []
         | "..", _ :: components -> components
         | component, _ -> component :: components)
       []
       (String.split_on_char '/' path))

(* A name for [file] that the linker and the archiver use verbatim. They
   look up an implicit name (including one of the form [dir/file]) in the
   load path. For a file that this command created or named, that search
   could find another file of the same name, or no file at all under
   -nocwd. *)
let explicit file =
  if Filename.is_implicit file then Filename.current_dir_name / file else file

(* The extensions of the files that the exporter writes for a unit: its code,
   its dependencies (see [dependencies]) and how to run its [main] (see
   [read_main]). *)
let ext_lcnf = ".lcnf"
let ext_deps = ".deps"
let ext_main = ".main"

(* The extension of the record of a unit compiled from a user's module (see
   [write_record]). *)
let ext_record = ".user"

(* The source files of the exporter, which Lean runs. *)
let exporter_files = [ "LcnfExport.lean"; "LcnfInterface.lean" ]

(* The Lean runtime, and the directories of the libraries that code compiled
   from Lean needs. *)
let runtime_dir = "+lean_runtime"
let runtime_archive = "lean_runtime"
let runtime_include_dirs = [ "+unix"; runtime_dir ]

(* The archive of the units compiled from Lean's libraries, in the Lean
   directory or the Lean library. *)
let library_archive = "lean_lib"

(* Returns the import of the runtime's interface [Lean_from_lcnf] among
   [imports], if there is one. *)
let find_lean_from_lcnf imports =
  List.find_opt
    (fun import ->
      String.equal
        (Compilation_unit.Name.to_string (Import_info.name import))
        "Lean_from_lcnf")
    imports

(* [Unix.realpath] and [Unix.readlink], which cannot be referenced from the
   compiler's library. The driver supplies them (see [set_unix]). *)
let realpath = ref (fun path -> path)
let readlink = ref (fun _ -> raise Not_found)

let set_unix unix =
  let module Unix = (val unix : Compiler_owee.Unix_intf.S) in
  (realpath := fun path -> Unix.realpath path);
  readlink := fun path -> Unix.readlink path

(* The greatest number of symbolic links followed when resolving a path.
   Linux has the same limit. *)
let max_symbolic_links = 40

(* The components of [path] after resolving symbolic links, both in its
   parent directories and in [path] itself. Neither [path] nor its nearest
   parents need exist. *)
let rec resolved_path ?(depth = 0) path =
  (* The parent is resolved first, so that a [..] after a link in it is
     not cancelled textually. *)
  let path =
    match !realpath (Filename.dirname path) with
    | parent when Sys.file_exists (Filename.dirname path) ->
        parent / Filename.basename path
    | _ | (exception _) -> path
  in
  match List.rev (path_components path) with
  | [] -> []
  | leaf :: rev_parent -> (
      let parent = "/" ^ String.concat "/" (List.rev rev_parent) in
      let parent =
        match !realpath parent with
        | resolved when Sys.file_exists parent -> path_components resolved
        | _ | (exception _) -> resolved_path ~depth parent
      in
      let full = "/" ^ String.concat "/" (parent @ [ leaf ]) in
      match !readlink full with
      | target when depth < max_symbolic_links ->
          resolved_path ~depth:(depth + 1)
            (if Filename.is_relative target then
               Filename.concat (Filename.dirname full) target
             else target)
      | _ | (exception _) -> parent @ [ leaf ])

(* The components of [path] after resolving symbolic links, by [realpath] if
   [path] exists. *)
let real_path_components path =
  match !realpath path with
  | resolved -> path_components resolved
  | exception _ -> resolved_path path

(* Whether the path with components [path] is [dir] or is below it. *)
let is_below path ~dir =
  Misc.Stdlib.List.is_prefix ~equal:String.equal dir ~of_:path

(** Returns the directory relative to which module names are formed, and the
    components of the name of the Lean module defined by [file]. The directory
    is [-lean-root] if given, and otherwise the directory containing the file.
    The components are the path of [file] below that directory. *)
let module_components file =
  let base = Filename.remove_extension (Filename.basename file) in
  match !Oxcaml_flags.lean_root with
  | None -> (Filename.dirname file, [ base ])
  | Some root -> (
      let rec below root_components file_components =
        match (root_components, file_components) with
        | [], _ :: _ -> Some file_components
        | r :: root_components, f :: file_components when String.equal r f ->
            below root_components file_components
        | _, _ -> None
      in
      match below (path_components root) (path_components file) with
      | Some components -> (
          match List.rev components with
          | leaf :: rev_dirs ->
              (root, List.rev (Filename.remove_extension leaf :: rev_dirs))
          | [] -> assert false)
      | None ->
          fatal
            "%s is not below the Lean root directory %s (named by -lean-root), \
             and the name of its module is its path below that directory: name \
             with -lean-root a directory that holds %s."
            file root file)

(* The unit of the module whose name has the given components (see
   [unitName] in LcnfInterface.lean). *)
let unit_of_components components =
  String.capitalize_ascii (String.concat "__" components)

(* The roots of the modules that the exporter imports, as units. Lean looks
   for all the modules of a root in the first directory of its search path
   that contains a file or a directory named after the root. The files of a
   user's module with one of these roots would therefore hide Lean's own
   modules from the exporter, in this compilation and in every later one. *)
let reserved_roots = [ "Init"; "Std"; "Lean"; "LcnfInterface" ]

(* Fails unless [components], the name of the module of [file], is a name
   that the exporter can be given and that maps to an OxCaml unit (see
   [checkUnitName] in LcnfExport.lean). Lean would otherwise elaborate the
   file before the exporter failed, without naming the component at fault.
   The unit joins the components, so only the first component must start
   with a letter: the module [Year.2022] has the unit [Year__2022]. *)
let check_module_name ~file ~unit components =
  let is_letter = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false in
  let is_rest = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
    | _ -> false
  in
  let is_identifier ~first component =
    String.length component > 0
    && (is_letter component.[0] || not first)
    && String.for_all is_rest component
  in
  let name = String.concat "." components in
  List.iteri
    (fun i component ->
      if not (is_identifier ~first:(i = 0) component) then
        fatal
          "%s: module %s maps to the OxCaml unit %s; expected each component \
           of the module name to consist of ASCII letters, digits, underscores \
           and apostrophes, and the first component to start with a letter, \
           which %S does not: rename the file or the directory."
          file name unit component)
    components;
  match components with
  | root :: _
    when List.exists
           (String.equal (String.capitalize_ascii root))
           reserved_roots ->
      fatal
        "%s: module %s cannot be compiled, because the names of modules of \
         Lean's own libraries or of the exporter also start with %s: Lean \
         would look for those modules where the files of this module are \
         written. Rename the module (the reserved first components are %s)."
        file name
        (String.capitalize_ascii root)
        (String.concat ", " reserved_roots)
  | _ :: _ | [] -> ()

(* Lean reads the directories that it searches from LEAN_PATH, where a colon
   separates them. *)
let check_no_colon ~what dir =
  if String.contains dir ':' then
    fatal
      "%s %s has a colon in its name, which LEAN_PATH cannot contain: Lean \
       would search other directories. Rename it, or name it through a link."
      what dir

(* Lean looks up the modules imported by a module in the directories of
   [path]. The exporter locates Lean's libraries by running [lean], so the
   directory of the executable must be in PATH. *)
let lean ~path arguments =
  let executable = !Oxcaml_flags.lean_executable in
  let search =
    if
      Filename.is_implicit executable
      && String.equal (Filename.basename executable) executable
    then ""
    else
      Printf.sprintf "PATH=%s:\"$PATH\" " (quote (Filename.dirname executable))
  in
  Printf.sprintf "%sLEAN_PATH=%s %s %s" search
    (quote (String.concat ":" path))
    (quote executable) arguments

(** The directory containing the exporter, which is a Lean program. This is
    either one of the include directories or the directory in which the exporter
    is installed. *)
let export_directory ?(files = exporter_files) () =
  let installed = Config.standard_library / "lean_export" in
  let candidates =
    List.map
      (fun ({ path; _ } : Clflags.include_dir) ->
        Misc.expand_directory Config.standard_library path)
      (List.rev !Clflags.include_dirs)
    @ [ installed ]
  in
  match
    List.find_opt
      (fun dir -> List.for_all (fun file -> Sys.file_exists (dir / file)) files)
      candidates
  with
  | Some dir -> dir
  | None ->
      fatal
        "Cannot find %s, the Lean tools of ocamlopt, in %s: add -I DIR for a \
         directory that has them, or install them again."
        (String.concat " and " files)
        (String.concat ", " candidates)

(* The directories that OxCaml searches for compiled units, in order, as
   given by the load path that the compiler builds. These are the current
   directory (unless -nocwd), those of OCAMLPARAM and -I, the standard
   library, then those of -H. *)
let include_directories () =
  Compmisc.init_path ();
  let { Load_path.visible; hidden } = Load_path.get_paths () in
  List.map
    (fun ({ path; _ } : Clflags.include_dir) ->
      if String.equal path "" then Filename.current_dir_name else path)
    (visible @ hidden)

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

(** The contents of [dir] depend on the version of Lean, on the Lean runtime and
    the exporter, on the compiler and on the format of [.cmx] files. The format
    is identified by its magic number, which is the same for all versions of
    this compiler that can read each other's files. If [record] is true, these
    versions are recorded in [dir] unless they have been already. *)
let check_versions ~dir ~export ~record =
  let found = temporary "VERSION" in
  run ~what:"Asking Lean its version"
    (lean ~path:[] (Printf.sprintf "--version > %s" (quote found)));
  let versions =
    [
      "cmx-format " ^ Config.cmx_magic_number;
      "compiler " ^ Lazy.force compiler_digest;
      "runtime "
      ^ digest_found
          ~dirs:
            (include_directories ()
            @ [ Misc.expand_directory Config.standard_library runtime_dir ])
          [ runtime_archive ^ Config.ext_lib ];
      "exporter "
      ^ Digest.to_hex
          (Digest.string
             (String.concat ""
                (List.map
                   (fun file -> Digest.file (export / file))
                   exporter_files)));
    ]
    @ List.map (fun line -> "lean " ^ line) (read_lines found)
  in
  let recorded = dir / "VERSION" in
  if record && not (Sys.file_exists recorded) then write_lines recorded versions
  else
    let found = read_lines recorded in
    if not (List.equal String.equal found versions) then
      let indent = List.map (fun line -> "    " ^ line) in
      if record then
        fatal "%s"
          (String.concat "\n"
             ([
                Printf.sprintf
                  "%s/VERSION records a version of Lean, of the Lean runtime, \
                   of the exporter, of the compiler or of the .cmx format that \
                   differs from the one used by this compiler."
                  dir;
                "  Found:";
              ]
             @ indent found @ [ "  Expected:" ] @ indent versions
             @ [
                 Printf.sprintf
                   "Remove %s, or name another directory with -lean-dir." dir;
               ]))
      else
        fatal
          "The Lean library %s was built with a version of Lean, of the Lean \
           runtime, of the exporter, of the compiler or of the .cmx format \
           that differs from the one used by this compiler (see %s/VERSION): \
           build it again with -lean-make-library."
          dir dir

let add_include_directory path =
  if
    not
      (List.exists
         (fun (dir : Clflags.include_dir) -> String.equal dir.path path)
         !Clflags.include_dirs)
  then
    let dir : Clflags.include_dir = { path; cmx_guaranteed = false } in
    Clflags.include_dirs := dir :: !Clflags.include_dirs

let unit_of_module name = unit_of_components (String.split_on_char '.' name)

(* The files generated by the exporter for a unit, [UNIT.deps] and
   [UNIT.lcnf], are looked up in a list of directories. Without
   -lean-library, this is the Lean directory. With -lean-library, it is the
   directory of the output, the directories of the load path (see
   [include_directories]), then the library. *)
let find ~search unit extension =
  List.find_map
    (fun dir ->
      let file = dir / (unit ^ extension) in
      if Sys.file_exists file then Some file else None)
    search

let read_unit_file ~search unit extension =
  match find ~search unit extension with
  | Some file -> read_lines file
  | None -> []

(** The units on which a unit depends, as recorded by the exporter. First come
    the units of the modules with initialisers that Lean initialises before the
    unit's module, in the order of its imports. Then come the other units to
    which it refers. *)
let dependencies ~search unit =
  List.filter_map
    (fun name ->
      if String.equal name "" then None else Some (unit_of_module name))
    (read_unit_file ~search unit ext_deps)

(** The order in which the given units are archived, and hence initialised. Each
    unit comes after those of the given units on which it depends. The order
    depends only on the set of units and their dependencies, not on the order in
    which they were compiled. The units are visited in alphabetical order, each
    preceded by its dependencies in the order returned by {!dependencies}. *)
let archive_order ~search units =
  let units = List.sort_uniq String.compare units in
  let archived = Hashtbl.create 64 in
  List.iter (fun unit -> Hashtbl.replace archived unit false) units;
  let rec visit order unit =
    match Hashtbl.find_opt archived unit with
    | None | Some true -> order
    | Some false ->
        Hashtbl.replace archived unit true;
        unit :: List.fold_left visit order (dependencies ~search unit)
  in
  List.rev (List.fold_left visit [] units)

(** Adds the new units among [units] to the record of library units in [dir].
    Returns all the recorded units, and whether the record changed. *)
let record_library_units ~dir units =
  let file = dir / "LIBRARY" in
  let recorded = read_lines file in
  let all = List.sort_uniq String.compare (recorded @ units) in
  let changed = not (List.equal String.equal recorded all) in
  if changed then write_lines file all;
  (all, changed)

(** Whether the unit has its own initialisers to run. Lean runs the initialisers
    of every module imported by a program, so such a unit must be linked even if
    no code refers to it. *)
let has_initialisers lines =
  List.exists
    (fun line ->
      String.starts_with ~prefix:"(init-order" line && String.contains line '"')
    lines

type main = { arguments : bool; exit_code : bool }

(* Parses the words with which the exporter describes how a program runs the
   [main] of a Lean module (see [entryPoint] in LcnfInterface.lean). The
   words are either [none], if the module declares no [main], or [args] or
   [no-args] followed by [exit-code] or [no-exit-code]. Returns [None] in the
   first case. *)
let main_of_words ~file words =
  let flag word ~set ~unset =
    if String.equal word set then true
    else if String.equal word unset then false
    else fatal "%s: %s is neither %s nor %s" file word set unset
  in
  match words with
  | [ "none" ] -> None
  | [ arguments; exit_code ] ->
      Some
        {
          arguments = flag arguments ~set:"args" ~unset:"no-args";
          exit_code = flag exit_code ~set:"exit-code" ~unset:"no-exit-code";
        }
  | _ ->
      fatal
        "%s: %S does not describe how to run main (expected none, or args or \
         no-args followed by exit-code or no-exit-code)"
        file (String.concat " " words)

let words_of_main = function
  | None -> "none"
  | Some { arguments; exit_code } ->
      (if arguments then "args" else "no-args")
      ^ if exit_code then " exit-code" else " no-exit-code"

(* For each module that it exports, the exporter records in [UNIT.main] how
   a program runs the module's [main]. In the interface of the unit, the
   value for that declaration is always named [main]. A value named [main] in
   the interface does not show that the module declares [main], since in a
   module without [main] another declaration, such as [Main], can have that
   name. *)
let read_main file =
  match read_lines file with
  | [ line ] -> main_of_words ~file (String.split_on_char ' ' line)
  | [] when not (Sys.file_exists file) ->
      fatal "%s is missing: the Lean exporter writes it for each module" file
  | _ ->
      fatal "%s: expected a single line, as written by the Lean exporter" file

(* The record of a unit compiled from one of the user's modules, as opposed to
   a module of Lean's libraries. The record is kept in the Lean directory
   without -lean-library, and beside the [.cmx] file with it. Once the unit
   is compiled, the record contains the digests of the generated [.cmx] and
   object files, and describes how to run the module's [main]. The files
   being linked are checked against both digests, because under -opaque two
   modules with different [main]s can have the same [.cmx] file. *)
let digest file = Digest.to_hex (Digest.file file)

let write_record file ~output_prefix ~obj_ext main =
  write_lines file
    [
      "cmx " ^ digest (output_prefix ^ obj_ext);
      "object " ^ digest (output_prefix ^ Config.ext_obj);
      "main " ^ words_of_main main;
    ]

(* The units with their own initialisers that Lean initialises before
   [unit]. A program containing [unit] must be linked with them, whether or
   not its code refers to them. *)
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
    let is_found = Hashtbl.create 16 in
    let rec visit found unit =
      if Hashtbl.mem seen unit then found
      else (
        Hashtbl.add seen unit ();
        List.fold_left
          (fun found name ->
            let import = unit_of_module name in
            let found = visit found import in
            if has_initialisers import && not (Hashtbl.mem is_found import) then (
              Hashtbl.add is_found import ();
              import :: found)
            else found)
          found
          (read_unit_file ~search unit ext_deps))
    in
    List.filter (fun import -> not (String.equal import unit)) (visit [] unit)

let with_required_units units f =
  Oxcaml_flags.lean_required_units := units;
  Fun.protect f ~finally:(fun () -> Oxcaml_flags.lean_required_units := [])

(* The first line of the interface that the exporter generates for a module
   (see [writeMli] in LcnfInterface.lean) is the name of the module between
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

(* Fails if [mli], the interface in the Lean directory of the unit of the
   module of [file], was not generated for that module. The exporter would
   overwrite it. An interface generated for another module shows that the
   two modules have the same unit. Among the names that the exporter
   accepts, this is the case of two names that differ only in the case of
   their first letter. *)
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
      fatal
        "%s: the Lean modules %s and %s both map to the OxCaml unit %s, and %s \
         is the interface generated for %s: rename one of the modules. If the \
         module %s no longer exists, remove %s."
        file
        (String.concat "." components)
        other unit mli other other mli
    else
      fatal
        "%s was not generated by ocamlopt (its first line is not %S), but \
         ocamlopt would overwrite it: move it out of the Lean directory"
        mli header

(* Fails if there is a hand-written interface for the Lean module of [file],
   either beside the file or at the output prefix of its unit. The driver
   would otherwise ignore that interface. *)
let check_no_interface ~file ~components ~output_prefix =
  List.iter
    (fun mli ->
      if is_hand_written mli ~header:(interface_header components) then
        fatal
          "%s: there is an interface %s for this Lean module. ocamlopt \
           generates the interface of a Lean module from the Lean code, and \
           does not yet check a hand-written interface against it: it would \
           ignore %s and replace %s. Remove or rename %s."
          file mli mli (output_prefix ^ ".cmi") mli)
    (List.sort_uniq String.compare
       [ Filename.remove_extension file ^ ".mli"; output_prefix ^ ".mli" ])

type compilers = {
  interface : source_file:string -> output_prefix:string -> unit;
  implementation : source_file:string -> output_prefix:string -> unit;
  create_archive : string list -> string -> unit;
  obj_ext : string;
  lib_ext : string;
}

(* Calls [f], which compiles a file that the driver or the exporter generated.
   The options that change how OxCaml source is read (-open and the other
   options that bring names into scope, -nopervasives, -pp and -ppx) are
   given for the OxCaml files of the command. They would change the meaning
   of a generated file, so they do not apply to it. *)
let with_options_of_generated_files f =
  Misc.protect_refs
    [
      R (Clflags.scope_args, []);
      R (Clflags.nopervasives, false);
      R (Clflags.preprocessor, None);
      R (Clflags.all_ppx, []);
    ]
    f

(* Compiles a unit from the interface and code generated by the exporter,
   which are [source_prefix] followed by [.mli] and [.lcnf]. Warnings are
   disabled for the interface, since the user cannot act on a warning about
   a generated file. *)
let compile_unit compilers ~search ~source_prefix ~output_prefix unit =
  with_options_of_generated_files (fun () ->
      Warnings.without_warnings (fun () ->
          compilers.interface ~source_file:(source_prefix ^ ".mli")
            ~output_prefix);
      with_required_units (initialised_imports ~search unit) (fun () ->
          compilers.implementation ~source_file:(source_prefix ^ ext_lcnf)
            ~output_prefix))

(* The lines of [file], which the command described by [what] must have
   created. *)
let read_made ~what file =
  if not (Sys.file_exists file) then
    fatal "%s is missing after %s, which should have created it." file what;
  read_lines file

let elaborating ~file components =
  Printf.sprintf "%s: Lean's elaboration of the module %s" file
    (String.concat "." components)

let exporting ~file components =
  Printf.sprintf "%s: the export of the module %s from Lean" file
    (String.concat "." components)

(* Compiles into [dir] the module [LcnfInterface], which the exporter
   imports. *)
let make_interface_olean ~dir ~export =
  if not (Sys.file_exists (dir / "LcnfInterface.olean")) then
    run
      ~what:
        (Printf.sprintf "Compiling the exporter's LcnfInterface.lean into %s"
           dir)
      (lean ~path:[ dir ]
         (Printf.sprintf "--root=%s -o %s %s" (quote export)
            (quote (dir / "LcnfInterface.olean"))
            (quote (export / "LcnfInterface.lean"))))

(* Compiles the units of Lean's libraries that the exporter wrote to [dir]
   and that have not been compiled yet, and adds them to the record of
   library units in [dir]. The archive of all the recorded units is rebuilt
   if the record changed, if a unit was compiled or if the archive is
   missing.

   A unit that has lost one of its files is compiled again, and so is every
   unit that depends on it, directly or through other units. Two compilations
   of one unit do not produce the same interface, nor the same symbols: both
   depend on what the compiler process has compiled before. A unit compiled
   against the earlier files can therefore not be linked with the new ones.

   The units are not members of the pack of -for-pack, which is given for
   the user's own units. *)
let compile_library_units compilers ~dir units =
  let search = [ dir ] in
  (* The units that this call has compiled. *)
  let compiled = Hashtbl.create 16 in
  let depends_on_compiled unit =
    Hashtbl.length compiled > 0
    && List.exists (Hashtbl.mem compiled) (dependencies ~search unit)
  in
  (* Each list of units given to this function has the dependencies of a unit
     before the unit. *)
  let compile_if_needed unit =
    let output_prefix = dir / unit in
    let is_complete =
      List.for_all
        (fun extension -> Sys.file_exists (output_prefix ^ extension))
        [ ".cmi"; compilers.obj_ext; Config.ext_obj ]
    in
    if
      (not (Hashtbl.mem compiled unit))
      && ((not is_complete) || depends_on_compiled unit)
    then (
      Misc.protect_refs
        [
          R (Oxcaml_flags.lean_library_unit, true); R (Clflags.for_package, None);
        ]
        (fun () ->
          compile_unit compilers ~search ~source_prefix:output_prefix
            ~output_prefix unit);
      Hashtbl.replace compiled unit ())
  in
  List.iter compile_if_needed units;
  let all_library_units, changed = record_library_units ~dir units in
  let archived_units = archive_order ~search all_library_units in
  (* The archive also contains the units needed by other programs, whose
     object files may since have been removed. *)
  List.iter compile_if_needed archived_units;
  let archive = dir / (library_archive ^ compilers.lib_ext) in
  if
    changed
    || Hashtbl.length compiled > 0
    || not
         (Sys.file_exists archive
         && Sys.file_exists (dir / (library_archive ^ Config.ext_lib)))
  then (
    (* The archiver finds its inputs through the load path, which has not been
       set up if nothing was compiled above. *)
    Compmisc.init_path ();
    compilers.create_archive
      (List.map
         (fun unit -> explicit ((dir / unit) ^ compilers.obj_ext))
         archived_units)
      archive)

(* The digest of the interface [lean_from_lcnf.cmi] of the runtime used by
   the link. This is the interface beside the [lean_runtime] archive. The
   archive is either given on the command line or, if the driver adds it,
   located as the linker would locate it (in the load path, then in
   [+lean_runtime]). The interface is never looked up by its own name in the
   load path, where it could be a project's module of the same name. *)
let runtime_marker_crc ~lib_ext objects =
  let archive = runtime_archive ^ lib_ext in
  let find file = try Some (Load_path.find file) with Not_found -> None in
  let found =
    match
      List.find_opt
        (fun file -> String.equal (Filename.basename file) archive)
        objects
    with
    | Some given -> find given
    | None -> (
        match find archive with
        | Some found -> Some found
        | None ->
            let path =
              Misc.expand_directory Config.standard_library runtime_dir
              / archive
            in
            if Sys.file_exists path then Some path else None)
  in
  match found with
  | None -> None
  | Some archive -> (
      match
        Cmi_format.read_cmi_lazy
          (Filename.dirname archive / "lean_from_lcnf.cmi")
      with
      | cmi ->
          Option.bind
            (find_lean_from_lcnf (Array.to_list cmi.cmi_crcs))
            Import_info.crc
      | exception (Cmi_format.Error _ | Sys_error _ | End_of_file | Failure _)
        ->
          fatal
            "The Lean runtime archive %s has no readable lean_from_lcnf.cmi \
             beside it. That interface identifies the units compiled from \
             Lean: install the runtime with its interfaces."
            archive)

(* A unit compiled from Lean imports the runtime's interface Lean_from_lcnf,
   which is how the link recognises it. If a project's module of that name
   came first in the search path, the unit would be taken for an OxCaml
   unit. *)
let check_marker ~file ~output_prefix ~obj_ext ~lib_ext =
  let imported =
    match Compilenv.read_unit_info (output_prefix ^ obj_ext) with
    | info, _ ->
        Option.bind
          (find_lean_from_lcnf info.Cmx_format.ui_imports_cmi)
          Import_info.crc
    | exception (Compilenv.Error _ | Sys_error _) -> None
  in
  match (imported, runtime_marker_crc ~lib_ext []) with
  | Some crc, Some runtime when String.equal crc runtime -> ()
  | _ ->
      let found =
        try Load_path.find_normalized "lean_from_lcnf.cmi"
        with Not_found -> "the search path"
      in
      fatal
        "%s: Lean_from_lcnf is a module of the Lean runtime, but a different \
         module of that name was imported (%s). A project must not have a \
         module named Lean_from_lcnf in the search path of a Lean compilation."
        file found

let lean_dir () = Option.value !Oxcaml_flags.lean_dir ~default:"_lean"

(* Checks the units of the user's modules that the module of [file] needs,
   directly or through other modules. Each was compiled by an earlier
   command, or earlier in this one, which recorded the digest of its [.cmx]
   file in [dir]. OxCaml must find that [.cmx] file in its search path, so
   that the unit being compiled records the version of each unit that it was
   compiled against, and a link with another version is rejected. Lean finds
   the module itself in [dir], whatever the search path of OxCaml. *)
let check_needed_units ~file ~dir ~obj_ext units =
  Compmisc.init_path ();
  List.iter
    (fun unit ->
      let record = dir / (unit ^ ext_record) in
      let cmx = unit ^ obj_ext in
      let found =
        match Load_path.find_normalized cmx with
        | found -> found
        | exception Not_found ->
            fatal
              "%s: the module needs the Lean module of unit %s, and %s is in \
               none of the directories that OxCaml searches. Add -I DIR for \
               the directory of %s, or compile that module first."
              file unit cmx cmx
      in
      match List.map (String.split_on_char ' ') (read_lines record) with
      | [ "cmx"; recorded ] :: _ when String.equal recorded (digest found) -> ()
      | [] ->
          fatal
            "%s: the module needs the Lean module of unit %s, whose last \
             compilation did not finish (%s is empty). Compile that module \
             again first."
            file unit record
      | _ :: _ ->
          fatal
            "%s: the module needs the Lean module of unit %s, and %s, which \
             OxCaml finds in its search path, is not the file produced by the \
             last compilation of that module (recorded in %s). Compile that \
             module again, or name the directory of its %s first with -I."
            file unit found record cmx)
    units

(* Compiles the module of [file] into the unit [unit] at [output_prefix],
   using the Lean directory as a cache. The units compiled from Lean's
   libraries, and the files generated by the exporter for the module, are
   written to the Lean directory. *)
let compile_with_cache compilers ~export ~file ~root ~components ~unit
    ~output_prefix =
  let dir = lean_dir () in
  check_no_colon ~what:"The Lean directory" dir;
  claim_directory dir;
  check_versions ~dir ~export ~record:true;
  add_include_directory dir;
  List.iter add_include_directory runtime_include_dirs;
  make_interface_olean ~dir ~export;
  let olean = List.fold_left ( / ) dir components ^ ".olean" in
  make_directory (Filename.dirname olean);
  (* The record of the unit stays empty until the unit is compiled, so that
     the files of an earlier compilation are not linked with those of this
     one. *)
  let record = dir / (unit ^ ext_record) in
  write_lines record [];
  run
    ~what:(elaborating ~file components)
    (lean ~path:[ dir ]
       (Printf.sprintf "%s --root=%s -o %s %s"
          (String.concat " " (List.rev_map quote !Oxcaml_flags.lean_options))
          (quote root) (quote olean) (quote file)));
  (* The exporter skips a module whose [.deps] file already exists. *)
  let deps = dir / (unit ^ ext_deps) in
  check_generated (dir / (unit ^ ".mli")) ~file ~unit ~components;
  if Sys.file_exists deps then Sys.remove deps;
  let main_file = dir / (unit ^ ext_main) in
  if Sys.file_exists main_file then Sys.remove main_file;
  let export_what = exporting ~file components in
  run ~what:export_what
    (lean ~path:[ dir ]
       (Printf.sprintf "--run %s --closure %s %s"
          (quote (export / "LcnfExport.lean"))
          (quote dir)
          (quote (String.concat "." components))));
  let main = read_main main_file in
  (* The units that the module needs. Those with a record are units of the
     user's modules, and the others are units of Lean's libraries. *)
  let users, libraries =
    List.partition
      (fun unit -> Sys.file_exists (dir / (unit ^ ext_record)))
      (read_made ~what:export_what (dir / "ORDER"))
  in
  compile_library_units compilers ~dir libraries;
  check_needed_units ~file ~dir ~obj_ext:compilers.obj_ext
    (List.filter (fun needed -> not (String.equal needed unit)) users);
  compile_unit compilers ~search:[ dir ] ~source_prefix:(dir / unit)
    ~output_prefix unit;
  check_marker ~file ~output_prefix ~obj_ext:compilers.obj_ext
    ~lib_ext:compilers.lib_ext;
  write_record record ~output_prefix ~obj_ext:compilers.obj_ext main

(* The extensions of the extra files that Lean writes beside the [.olean]
   file of a module, for a file under [module] (Lean's module system). Each
   extension follows the path of the module. Lean reads these files when
   another module imports the module. *)
let module_extensions = [ ".olean.server"; ".olean.private"; ".ir"; ".ir.sig" ]

(* Compiles the module of [file] against a library. The files of the module
   are written beside [output_prefix], and nothing else is written except in
   a temporary directory. *)
let compile_with_library compilers ~library ~export ~file ~root ~components
    ~unit ~output_prefix =
  check_library library;
  check_no_colon ~what:"The Lean library" library;
  check_versions ~dir:library ~export ~record:false;
  let output_dir = Filename.dirname output_prefix in
  let module_path = List.fold_left ( / ) output_dir components in
  (* The outputs of the command are the files of the unit, and the files that
     Lean writes for the module beside its [.olean] file. Before anything is
     written, their paths are compared with that of the library, with
     symbolic links resolved both in their parents and in the files
     themselves. *)
  (* [resolved_path] drops [..] before it resolves links: an output path
     with [..] after a link to the library would escape the check. *)
  if List.exists (String.equal "..") (String.split_on_char '/' output_prefix)
  then
    fatal
      "%s: the output %s has a .. component, which is not allowed with \
       -lean-library (a link before it could lead into the library): name the \
       output without .."
      file output_prefix;
  let library_path = real_path_components library in
  let unit_outputs =
    List.map (( ^ ) output_prefix)
      [
        ext_lcnf;
        ".mli";
        ext_deps;
        ext_record;
        ".cmi";
        compilers.obj_ext;
        Config.ext_obj;
      ]
    @ (if !Clflags.binary_annotations then
         [ output_prefix ^ ".cmt"; output_prefix ^ ".cmti" ]
       else [])
    @ if !Clflags.keep_asm_file then [ output_prefix ^ ".s" ] else []
  in
  List.iter
    (fun output ->
      if is_below (resolved_path output) ~dir:library_path then
        fatal
          "%s: the output %s would be in the Lean library %s, which is never \
           changed once complete: write it elsewhere."
          file output library)
    (unit_outputs @ List.map (( ^ ) module_path) (".olean" :: module_extensions));
  let known = output_dir :: include_directories () in
  List.iter
    (fun dir ->
      if String.contains dir ':' then
        fatal
          "%s: the directory %s, searched for compiled modules, has a colon in \
           its name, which LEAN_PATH cannot hold: Lean would search other \
           directories than OxCaml. Rename it, or name it through a link."
          file dir)
    known;
  let search = known @ [ library ] in
  List.iter add_include_directory (library :: output_dir :: runtime_include_dirs);
  (* The files that Lean writes for a file under [module] are outputs only
     with -lean-module. Without that option, an existing file of this kind is
     not touched. It may belong to the user, or have been left by a
     compilation of the file when the file was under [module], in which case
     an importing module would read it. *)
  let olean = module_path ^ ".olean" in
  let module_files = List.map (( ^ ) module_path) module_extensions in
  (if not !Oxcaml_flags.lean_module then
     match List.filter Sys.file_exists module_files with
     | [] -> ()
     | there ->
         fatal
           "%s: %s already %s. Lean writes such files for a file that starts \
            with module (Lean's module system), and reads them when another \
            module imports that module. Without -lean-module, they are not \
            outputs of this command, so they are not replaced. If they were \
            left by an earlier compilation, remove them. If %s starts with \
            module, give -lean-module."
           file (String.concat ", " there)
           (if List.length there = 1 then "exists" else "exist")
           file);
  (* Existing outputs are removed before anything is written, so that each
     output is a new file. Nothing is written through an existing name, which
     could for example be a hard link to a file of the library. *)
  List.iter
    (fun file -> if Sys.file_exists file then Sys.remove file)
    (unit_outputs
    @ (olean :: (if !Oxcaml_flags.lean_module then module_files else [])));
  (* The record of the unit stays empty until the unit is compiled, so that
     the files of an earlier compilation are not linked with those of this
     one. *)
  let record = output_prefix ^ ext_record in
  write_lines record [];
  make_directory (Filename.dirname olean);
  run
    ~what:(elaborating ~file components)
    (lean ~path:search
       (Printf.sprintf "%s --root=%s -o %s %s"
          (String.concat " " (List.rev_map quote !Oxcaml_flags.lean_options))
          (quote root) (quote olean) (quote file)));
  (* The outputs of the command must be determined by its command line. A
     file under [module] makes Lean write more files, so -lean-module states
     whether the file is under [module], and this is checked here. *)
  let is_module = List.for_all Sys.file_exists module_files in
  if is_module && not !Oxcaml_flags.lean_module then (
    (* These files did not exist before Lean wrote them. *)
    List.iter Sys.remove module_files;
    fatal
      "%s starts with module (Lean's module system), so Lean also wrote %s, \
       which are needed by any module that imports it. Give -lean-module, \
       which declares these files as outputs of the command."
      file
      (String.concat ", " module_files))
  else if !Oxcaml_flags.lean_module && not is_module then
    fatal
      "%s: -lean-module is given, but the file does not start with module \
       (Lean's module system), and Lean wrote none of %s: remove -lean-module."
      file
      (String.concat ", " module_files);
  let exported = temporary unit in
  let export_what = exporting ~file components in
  run ~what:export_what
    (lean ~path:search
       (Printf.sprintf "--run %s --only %s --library %s %s %s"
          (quote (export / "LcnfExport.lean"))
          (quote (exported ^ ext_lcnf))
          (quote library)
          (String.concat " "
             (List.map (fun dir -> "--known " ^ quote dir) known))
          (quote (String.concat "." components))));
  let main = read_main (exported ^ ext_main) in
  List.iter
    (fun extension ->
      ignore (read_made ~what:export_what (exported ^ extension) : string list);
      In_channel.with_open_bin (exported ^ extension) (fun source ->
          Out_channel.with_open_bin (output_prefix ^ extension) (fun target ->
              Misc.copy_file source target)))
    [ ext_lcnf; ".mli"; ext_deps ];
  compile_unit compilers ~search ~source_prefix:output_prefix ~output_prefix
    unit;
  check_marker ~file ~output_prefix ~obj_ext:compilers.obj_ext
    ~lib_ext:compilers.lib_ext;
  write_record record ~output_prefix ~obj_ext:compilers.obj_ext main

(* Requests that the driver cannot carry out for a Lean file are rejected
   before anything is run or written. *)
(* Rejects -I-manifest and -H-manifest, whose entries take precedence over
   directories in the load path. The driver checks the directories that Lean
   and OxCaml search for a module, and cannot check a manifest. *)
let check_no_manifest what =
  match (!Clflags.include_manifests, !Clflags.hidden_include_manifests) with
  | [], [] -> ()
  | _ :: _, _ | _, _ :: _ ->
      fatal
        "%s: -I-manifest and -H-manifest cannot be used with Lean code: the \
         driver checks that Lean and OxCaml take a module from the same \
         directory, which it cannot do for the entries of a manifest."
        what

let check_supported file =
  check_no_manifest file;
  let classic =
    match !Oxcaml_flags.Flambda2.classic_mode with
    | Set classic -> classic
    | Default ->
        (Oxcaml_flags.Flambda2.default_for_opt_level !Oxcaml_flags.opt_level)
          .classic_mode
  in
  if classic then
    fatal
      "%s: Lean files cannot be compiled in classic mode (-Oclassic): use the \
       normal Flambda 2 mode, as with -O3."
      file;
  (match Clflags.jsir_target () with
  | Some target ->
      fatal
        "%s: %s cannot compile Lean files: use ocamlopt for native code, in \
         the normal Flambda 2 mode."
        file
        (Clflags.Jsir_target.program_name target)
  | None -> ());
  if !Clflags.print_types then
    fatal
      "%s: -i is not supported for Lean files: the interface of a Lean module \
       is generated from it, as UNIT.mli in the Lean directory or beside the \
       output with -lean-library."
      file;
  let has_parameters =
    match !Clflags.parameters with [] -> false | _ :: _ -> true
  in
  if
    !Clflags.as_parameter || has_parameters
    || Option.is_some !Clflags.as_argument_for
  then
    fatal
      "%s: -as-parameter, -parameter and -as-argument-for are not supported \
       for Lean files: the unit of a Lean module is neither a parameter nor an \
       argument, and has no parameters."
      file;
  match !Clflags.stop_after with
  | Some pass ->
      fatal
        "%s: -stop-after %s is not supported for Lean files, which are always \
         compiled to the end."
        file
        (Clflags.Compiler_pass.to_string pass)
  | None -> ()

(* The directories of -I as they were when the first Lean file of the command
   was compiled, and the directories added since by the compilations of Lean
   files of the command, the last added first (as in [Clflags.include_dirs]).
   The OxCaml files that follow a Lean file are compiled with both. *)
let given_include_dirs = ref None
let added_include_dirs = ref []

let compile ~interface ~implementation ~create_archive ~obj_ext ~lib_ext file =
  check_supported file;
  let compilers =
    { interface; implementation; create_archive; obj_ext; lib_ext }
  in
  let root, components = module_components file in
  let unit = unit_of_components components in
  check_module_name ~file ~unit components;
  let export = export_directory () in
  let output_prefix = Compenv.output_prefix (root / (unit ^ ".lean")) in
  if not (String.equal (Filename.basename output_prefix) unit) then
    fatal
      "%s: the output of the Lean module %s must be named after its unit %s \
       (with -o %s.cmx, or no -o), not %s: the unit of a file is named after \
       its output, and the files that the exporter makes for the module are \
       named after the unit."
      file
      (String.concat "." components)
      unit unit
      (Filename.basename output_prefix);
  check_no_interface ~file ~components ~output_prefix;
  (* With -lean-library, a Lean file is compiled with the directories of -I
     and those added by its own compilation. The directories added for an
     earlier Lean file of the command are not used, since Lean and the
     exporter would then look for modules there. Without -lean-library, Lean
     only searches the Lean directory, and the directories added for the
     earlier Lean files are kept, so that OxCaml finds the units of those
     files (see [check_needed_units]). The OxCaml files that follow a Lean
     file are compiled with the directories of -I and all the added
     directories (the runtime, the Lean directory or library, and the
     directories of the Lean units compiled earlier), as described in
     LEAN-USER-GUIDE.md. *)
  let given =
    match !given_include_dirs with
    | Some given -> given
    | None ->
        given_include_dirs := Some !Clflags.include_dirs;
        !Clflags.include_dirs
  in
  (Clflags.include_dirs :=
     match !Oxcaml_flags.lean_library with
     | None -> !added_include_dirs @ given
     | Some _ -> given);
  Misc.try_finally
    ~always:(fun () ->
      add_include_directory (Filename.dirname output_prefix);
      let is_given (dir : Clflags.include_dir) =
        List.exists
          (fun (given : Clflags.include_dir) ->
            String.equal given.path dir.path)
          given
      in
      let is_added (dir : Clflags.include_dir) =
        List.exists
          (fun (added : Clflags.include_dir) ->
            String.equal added.path dir.path)
          !added_include_dirs
      in
      added_include_dirs :=
        List.filter
          (fun dir -> not (is_given dir || is_added dir))
          !Clflags.include_dirs
        @ !added_include_dirs;
      Clflags.include_dirs := !added_include_dirs @ given)
    (fun () ->
      try
        match !Oxcaml_flags.lean_library with
        | None ->
            compile_with_cache compilers ~export ~file ~root ~components ~unit
              ~output_prefix
        | Some library ->
            compile_with_library compilers ~library ~export ~file ~root
              ~components ~unit ~output_prefix
      with Sys_error message -> fatal "%s: %s" file message);
  explicit (output_prefix ^ obj_ext)

let make_library ~interface ~implementation ~create_archive ~obj_ext ~lib_ext
    dir =
  let compilers =
    { interface; implementation; create_archive; obj_ext; lib_ext }
  in
  let modules =
    match !Oxcaml_flags.lean_modules with
    | [] ->
        fatal
          "-lean-make-library %s: name the modules of the library with \
           -lean-modules M1,M2,..."
          dir
    | modules -> modules
  in
  if
    Sys.file_exists dir
    && not (Sys.is_directory dir && Array.length (Sys.readdir dir) = 0)
  then
    fatal
      "-lean-make-library %s: %s exists and is not an empty directory. A \
       library is made once, into a directory that does not exist yet or is \
       empty: remove it first."
      dir dir;
  check_supported ("-lean-make-library " ^ dir);
  check_no_colon ~what:"The Lean library" dir;
  let export = export_directory () in
  claim_directory dir;
  check_versions ~dir ~export ~record:true;
  List.iter add_include_directory (dir :: runtime_include_dirs);
  make_interface_olean ~dir ~export;
  let export_what =
    Printf.sprintf "the export of the modules of the library %s from Lean" dir
  in
  run ~what:export_what
    (lean ~path:[ dir ]
       (Printf.sprintf "--run %s --closure %s --imports %s"
          (quote (export / "LcnfExport.lean"))
          (quote dir)
          (String.concat " " (List.map quote modules))));
  compile_library_units compilers ~dir
    (read_made ~what:export_what (dir / "ORDER"));
  write_lines (dir / complete_marker)
    [ "This Lean library is complete, and is never changed." ]

let print_dependencies files =
  (match files with
  | [] ->
      fatal "-lean-deps prints the imports of .lean files: give at least one."
  | _ :: _ -> ());
  List.iter
    (fun file ->
      if not (Filename.check_suffix file ".lean") then
        fatal
          "-lean-deps prints the imports of .lean files only: %s is not one."
          file;
      if not (Sys.file_exists file) then
        fatal "-lean-deps: the file %s does not exist." file;
      ignore (module_components file : string * string list))
    files;
  let export = export_directory ~files:[ "LcnfDeps.lean" ] () in
  (* The program reports its own errors. *)
  match
    command_status
      (lean ~path:[]
         (Printf.sprintf "--run %s %s"
            (quote (export / "LcnfDeps.lean"))
            (String.concat " " (List.map quote files))))
  with
  | 0 -> ()
  | 127 -> lean_not_found ~what:"-lean-deps"
  | _ -> raise (Compenv.Exit_with_status 2)

let check_flags ~inputs =
  let given flag = function Some (_ : string) -> [ flag ] | None -> [] in
  let fail_with_others flag ~why others =
    match others with
    | [] -> ()
    | other :: _ -> fatal "%s cannot be given with %s: %s." flag other why
  in
  (match !Oxcaml_flags.lean_make_library with
  | Some _ -> (
      fail_with_others "-lean-make-library" ~why:"it only builds a Lean library"
        (given "-lean-dir" !Oxcaml_flags.lean_dir
        @ given "-lean-library" !Oxcaml_flags.lean_library
        @ if !Oxcaml_flags.lean_deps then [ "-lean-deps" ] else []);
      match inputs with
      | [] -> ()
      | _ :: _ ->
          fatal
            "-lean-make-library only builds a Lean library: give the files %s \
             in a separate command."
            (String.concat " " inputs))
  | None -> (
      match !Oxcaml_flags.lean_modules with
      | [] -> ()
      | _ :: _ ->
          fatal
            "-lean-modules only applies with -lean-make-library, which builds \
             a library of those modules."));
  fail_with_others "-lean-library"
    ~why:
      "they are alternative ways of compiling Lean files, against a library \
       built beforehand or with a Lean directory used as a cache. Give only \
       one"
    (match !Oxcaml_flags.lean_library with
    | Some _ -> given "-lean-dir" !Oxcaml_flags.lean_dir
    | None -> []);
  if !Oxcaml_flags.lean_module && Option.is_none !Oxcaml_flags.lean_library then
    fatal
      "-lean-module only applies with -lean-library, where the outputs of a \
       command are determined by its command line. Without -lean-library, the \
       files that Lean writes for a module go into the Lean directory.";
  (* Whether the command links a program, as the driver decides once it has
     compiled the files. *)
  let linking =
    not
      (!Clflags.compile_only || !Clflags.print_types || !Clflags.make_archive
     || !Clflags.make_package || !Clflags.instantiate || !Clflags.functorize
     || !Clflags.shared || !Oxcaml_flags.lean_deps
      || Option.is_some !Oxcaml_flags.lean_make_library
      ||
      match !Clflags.stop_after with
      | Some pass -> Clflags.Compiler_pass.is_compilation_pass pass
      | None -> false)
  in
  match !Oxcaml_flags.lean_task_fibers with
  | Some (_ : bool) when not linking ->
      fatal
        "-lean-task-fibers and -no-lean-task-fibers only apply when a program \
         is linked"
  | Some _ | None -> ()

let entry_point unit { arguments; exit_code } =
  [
    Printf.sprintf
      "(* The entry point of a program, made by ocamlopt for the Lean module \
       of unit %s. *)"
      unit;
    "let () =";
    "  Lean_types.Program.start ();";
    "  Lean_types.Program.run (fun () ->";
    Printf.sprintf "    match %s.main %s() with" unit
      (if arguments then "(Lean_types.Program.arguments ()) " else "");
    (if exit_code then "    | Ok code -> exit code" else "    | Ok () -> ()");
    "    | Error error ->";
    "      Lean_types.Program.uncaught_error";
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
  let by_name = Hashtbl.create 16 in
  (* If several files define a unit, imports are checked against the first. *)
  List.iter
    (fun (file, (info : Cmx_format.unit_infos), crc) ->
      let name = Compilation_unit.name_as_string info.ui_unit in
      if not (Hashtbl.mem by_name name) then Hashtbl.add by_name name (file, crc))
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
              match Hashtbl.find_opt by_name name with
              | Some (other_file, crc) when not (String.equal crc expected) ->
                  fatal
                    "Cannot link %s with %s: %s was compiled against a version \
                     of unit %s different from the one in %s. Recompile it \
                     against %s, or link the %s.cmx that it was compiled \
                     against: the two may come from different directories that \
                     both contain the unit."
                    file other_file file name other_file other_file name
              | Some _ | None -> ()))
        info.ui_imports_cmx)
    units

(* Whether a [.cmx] file is that of a unit compiled from Lean. Such a unit
   imports the interface of the runtime's Lean_from_lcnf with the runtime's
   digest, as opposed to a project's module of the same name. Every unit
   compiled from Lean imports it, and no other unit needs to. A pack is
   excluded: it inherits the imports of its members, and is treated like
   other units. [marker] is the runtime's digest. It is only forced for a
   unit that imports an interface of that name, so that a link without such a
   unit does not depend on the Lean runtime. *)
let imports_lean_from_lcnf ~marker file =
  match Compilenv.read_unit_info file with
  | info, _ -> (
      match info.Cmx_format.ui_defines with
      | _ :: _ :: _ -> false
      | [] | [ _ ] -> (
          match find_lean_from_lcnf info.ui_imports_cmi with
          | None -> false
          | Some import -> (
              match (Import_info.crc import, Lazy.force marker) with
              | Some crc, Some runtime -> String.equal crc runtime
              | None, _ | _, None -> false)))
  | exception (Compilenv.Error _ | Sys_error _) -> false

(* For a [.cmx] file that this compiler produced from a Lean module, returns
   the [.cmx] file as the linker finds it, the unit, and how to run the
   module's [main]. The record of the unit must show that the [.cmx] file
   and the object file beside it are the files that were produced. *)
let lean_unit ~record_of ~marker ~obj_ext file =
  match find_unit_file ~obj_ext file with
  | None -> None
  | Some file when not (imports_lean_from_lcnf ~marker file) -> None
  | Some file when not (Filename.check_suffix file obj_ext) ->
      (* Found through a manifest, which may give it a different name. *)
      check_no_manifest file;
      None
  | Some file -> (
      let prefix = Filename.chop_suffix file obj_ext in
      let unit = String.capitalize_ascii (Filename.basename prefix) in
      let record = record_of ~prefix unit in
      let object_file = prefix ^ Config.ext_obj in
      match List.map (String.split_on_char ' ') (read_lines record) with
      | [] when not (Sys.file_exists record) ->
          fatal
            "Cannot link %s: it was made from the Lean module of unit %s (it \
             imports Lean_from_lcnf), but %s, the record of how it was \
             compiled, is missing. %s"
            file unit record
            (match !Oxcaml_flags.lean_library with
            | None ->
                "If the module was compiled with another Lean directory (for \
                 example, from another working directory) or with \
                 -lean-library, give -lean-dir or -lean-library to the link as \
                 well. Otherwise, compile the module again."
            | Some _ -> "Compile the module again.")
      | [] ->
          fatal
            "Cannot link %s: %s records that ocamlopt started to compile the \
             Lean module of unit %s and did not finish. Compile the module \
             again."
            file record unit
      | [ [ "cmx"; cmx ]; [ "object"; obj ]; "main" :: main ] ->
          let main = main_of_words ~file:record main in
          if
            String.equal cmx (digest file)
            && Sys.file_exists object_file
            && String.equal obj (digest object_file)
          then Some (file, unit, main)
          else
            fatal
              "Cannot link %s: %s records the last compilation by ocamlopt of \
               the Lean module of unit %s, and %s and %s are not the files \
               produced by that compilation. Compile the module again and link \
               the files that this produces. Compiling the .lcnf file of a \
               Lean module directly, which is intended only for the driver and \
               for tests, does not update %s."
              file record unit file object_file record
      | _ :: _ ->
          fatal
            "%s: unexpected contents (expected the lines cmx DIGEST and object \
             DIGEST, then main followed by how to run main)"
            record)

(* The size of a fiber stack, in words. This is the size of the main stack,
   unless the limit on the stack size has been raised. *)
let task_fiber_stack = "Xfiber_stack_size=1M"

(* The size of the minor heap, in words, that [Lean_types.Program.start]
   sets. A domain created later starts with the size that the program
   started with, and would otherwise run a collection to enlarge its minor
   heap as it starts (see [Lean_task.adopt_minor_heap]). *)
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
            | _, Some (_, unit, Some (_ : main)) -> Some unit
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
            | Some (_ : main) -> "which is " ^ last ^ "."
            | None ->
                Printf.sprintf
                  "and that unit, %s, is a Lean module without main. Give last \
                   the unit whose main is to be run."
                  last))
  | (_, None) :: _ | [] -> ()

let link_inputs ~implementation ~obj_ext ~lib_ext objects =
  (* The locations of the records of the units compiled from Lean, and of the
     archive of the units of Lean's libraries. *)
  let record_of, lean_lib =
    match !Oxcaml_flags.lean_library with
    | None ->
        let dir = lean_dir () in
        ((fun ~prefix:_ unit -> dir / (unit ^ ext_record)), dir)
    | Some library -> ((fun ~prefix _ -> prefix ^ ext_record), library)
  in
  Compmisc.init_path ();
  let found =
    let marker = lazy (runtime_marker_crc ~lib_ext objects) in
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
      | Some true -> set_task_fibers ()
      | Some false | None -> ());
      objects
  | _ :: _ ->
      check_no_manifest "Linking units made from Lean";
      (match !Oxcaml_flags.lean_library with
      | None ->
          check_not_library lean_lib;
          if not (is_owned lean_lib) then not_owned lean_lib
      | Some library ->
          check_library library;
          check_versions ~dir:library ~export:(export_directory ())
            ~record:false;
          (* The program must not be written into the library either. *)
          let target =
            Option.value !Clflags.output_name
              ~default:Config.default_executable_name
          in
          if is_below (resolved_path target) ~dir:(real_path_components library)
          then
            fatal
              "The output %s would be in the Lean library %s, which is never \
               changed once complete: write it elsewhere."
              target library);
      List.iter add_include_directory (lean_lib :: runtime_include_dirs);
      check_unit_versions ~obj_ext objects;
      (match !Oxcaml_flags.lean_task_fibers with
      | Some true | None -> set_task_fibers ()
      | Some false -> ());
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
            runtime_archive ^ lib_ext;
            explicit (lean_lib / (library_archive ^ lib_ext));
          ]
      in
      let entry =
        match List.rev found with
        | (_, Some (file, unit, Some main)) :: _ ->
            let output_prefix = temporary ("Lean_main_of_" ^ unit) in
            let source_file = output_prefix ^ ".ml" in
            write_lines source_file (entry_point unit main);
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
              (fun () ->
                with_options_of_generated_files (fun () ->
                    Warnings.without_warnings (fun () ->
                        implementation ~source_file ~output_prefix)));
            [ explicit (output_prefix ^ obj_ext) ]
        | (_, (None | Some (_, _, None))) :: _ | [] -> []
      in
      (* The libraries come first, so that OxCaml code before the first unit
         compiled from Lean can use them too. *)
      libraries @ objects @ entry

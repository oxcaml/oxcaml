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

(* Runs a command that does [what], which says that it failed after what the
   command printed. *)
let run ~what command =
  match Ccomp.command command with
  | 0 -> ()
  | status ->
      fatal "%s failed (exit status %d). The command was:\n  %s" what status
        command

let ( / ) = Filename.concat
let quote = Filename.quote

let read_lines file =
  if Sys.file_exists file then
    In_channel.with_open_text file In_channel.input_lines
  else []

let write_lines file lines =
  Out_channel.with_open_text file (fun out ->
      List.iter
        (fun line ->
          Out_channel.output_string out line;
          Out_channel.output_char out '\n')
        lines)

let copy_file source target =
  let contents = In_channel.with_open_bin source In_channel.input_all in
  Out_channel.with_open_bin target (fun out ->
      Out_channel.output_string out contents)

(* Another compiler can make the same directory at the same time. *)
let rec make_directory dir =
  if not (Sys.file_exists dir) then (
    make_directory (Filename.dirname dir);
    try Sys.mkdir dir 0o777
    with Sys_error _ when Sys.file_exists dir && Sys.is_directory dir -> ())

let rec remove_tree path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun name -> remove_tree (path / name)) (Sys.readdir path);
      Sys.rmdir path)
    else Sys.remove path

(* A directory for what is made only to be used by this command (an entry
   point, the output of the exporter), removed when it ends. *)
let temporary_directory =
  lazy
    (let dir = Filename.temp_file "ocamlopt-lean" "" in
     Sys.remove dir;
     Sys.mkdir dir 0o700;
     at_exit (fun () -> try remove_tree dir with Sys_error _ -> ());
     dir)

let temporary name = Lazy.force temporary_directory / name

(* The file that marks the directory of [-lean-dir] as one that the driver
   made, or found empty, to keep what it makes from Lean: it writes, replaces
   and removes files there, and nowhere else but in the outputs of the units
   that it is asked to compile. *)
let owner_marker = "MADE-BY-OCAMLOPT"

let owner_text =
  [
    "ocamlopt keeps here what it makes when it compiles Lean files (see \
     -lean-dir).";
    "It writes, replaces and removes files in this directory: keep no others \
     in it.";
  ]

let is_owned dir = Sys.file_exists (dir / owner_marker)

(* The file that a Lean library has once it is complete; it is never changed
   afterwards. *)
let complete_marker = "COMPLETE"
let is_library dir = Sys.file_exists (dir / complete_marker)

let not_owned dir =
  fatal
    "The Lean directory %s (named by -lean-dir, by default _lean) is not \
     empty, and has no file %s to show that ocamlopt made it. ocamlopt writes, \
     replaces and removes files in that directory, so it does not use one that \
     may hold other files. Name with -lean-dir a directory that does not exist \
     yet or is empty, or remove %s if it only holds what an earlier ocamlopt \
     made from Lean."
    dir owner_marker dir

(* A library is never changed, so it is not used as the directory of
   -lean-dir, where units are added. *)
let check_not_library dir =
  if is_library dir then
    fatal
      "The Lean directory %s (named by -lean-dir, by default _lean) is a Lean \
       library made by -lean-make-library, which is never changed: name it \
       with -lean-library instead, or name another directory with -lean-dir."
      dir

let check_library dir =
  if not (Sys.file_exists dir && Sys.is_directory dir) then
    fatal
      "The Lean library %s (named by -lean-library) does not exist: make it \
       with -lean-make-library %s -lean-modules M1,M2,..."
      dir dir
  else if not (is_library dir) then
    fatal
      "%s (named by -lean-library) is not a complete Lean library: it has no \
       file %s, which -lean-make-library writes last. If it is the directory \
       of -lean-dir, name it with -lean-dir; otherwise remove it and make it \
       again with -lean-make-library %s -lean-modules M1,M2,..."
      dir complete_marker dir

(** Makes [dir], the directory of [-lean-dir], or checks that it may be used as
    such: the driver made it, or it is empty. *)
let claim_directory dir =
  if not (Sys.file_exists dir) then (
    let parent = Filename.dirname dir in
    make_directory parent;
    (* The directory appears with the marker in it, so that another compiler
       running at the same time never sees it without. *)
    let temporary =
      Filename.temp_file ~temp_dir:parent (Filename.basename dir) ".new"
    in
    Sys.remove temporary;
    Sys.mkdir temporary 0o777;
    write_lines (temporary / owner_marker) owner_text;
    try Sys.rename temporary dir
    with Sys_error _ ->
      (* Another compiler made it first. *)
      Sys.remove (temporary / owner_marker);
      Sys.rmdir temporary);
  if not (Sys.is_directory dir) then
    fatal "The Lean directory %s (named by -lean-dir) is not a directory" dir
  else if is_owned dir then check_not_library dir
  else if Array.length (Sys.readdir dir) = 0 then
    write_lines (dir / owner_marker) owner_text
  else not_owned dir

(** Whether [file] is there and is not what the exporter generated, whose first
    line is [header]. *)
let is_hand_written file ~header =
  Sys.file_exists file
  && not
       (In_channel.with_open_bin file (fun channel ->
            match In_channel.input_line channel with
            | Some first -> String.equal first header
            | None -> false))

let check_generated file ~header =
  if is_hand_written file ~header then
    fatal
      "%s was not generated by ocamlopt (its first line is not %S), and \
       ocamlopt would replace it: move it out of the Lean directory"
      file header

(* The components of a path, made absolute, without [.] and with each [..]
   taking out the component before it. *)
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

(* A name of [file] that the linker and the archiver take as it is: they
   search the load path for an implicit name ([dir/file] too), where they
   could find another file of that name, or none under -nocwd, for a file
   that this command made or named. *)
let explicit file =
  if Filename.is_implicit file then Filename.current_dir_name / file else file

(* [Unix.realpath] and [Unix.readlink], which the compiler's library cannot
   name: the driver gives them (see [set_unix]). *)
let realpath = ref (fun path -> path)
let readlink = ref (fun _ -> raise Not_found)

let set_unix unix =
  let module Unix = (val unix : Compiler_owee.Unix_intf.S) in
  (realpath := fun path -> Unix.realpath path);
  readlink := fun path -> Unix.readlink path

(* The components of [path] with symbolic links resolved, in its parents and
   in [path] itself, which need not exist (nor its nearest parents). *)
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
      | target when depth < 40 ->
          resolved_path ~depth:(depth + 1)
            (if Filename.is_relative target then
               Filename.concat (Filename.dirname full) target
             else target)
      | _ | (exception _) -> parent @ [ leaf ])

(** The directory that module names are relative to and the components of the
    Lean module that [file] defines: its path below that directory, which is
    [-lean-root] if given and otherwise the directory that holds the file. *)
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
      | Some components ->
          ( root,
            List.mapi
              (fun i component ->
                if i = List.length components - 1 then
                  Filename.remove_extension component
                else component)
              components )
      | None ->
          fatal
            "%s is not below the Lean root directory %s (named by -lean-root), \
             and the name of its module is its path below that directory: name \
             with -lean-root a directory that holds %s."
            file root file)

(* Lean finds the modules that a module imports in the directories of [path].
   The exporter finds Lean's libraries by running [lean], so the directory of
   the executable has to be on the path. *)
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

(** The directory that holds the exporter, a Lean program: one of the include
    directories, or the one it is installed in. *)
let export_directory ?(files = [ "LcnfExport.lean"; "LcnfInterface.lean" ]) () =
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

(* The directories that OxCaml searches for compiled units, in order, taken
   from the load path as the compiler builds it: the current directory
   (unless -nocwd), those of OCAMLPARAM and -I, the standard library, then
   those of -H. *)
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

(** What is in [dir] depends on the version of Lean, on the Lean runtime and the
    exporter, and on the format of [.cmx] files (its magic number, which stays
    the same across versions of this compiler that can read each other's files).
    They are recorded there, if [record] and they are not yet. *)
let check_versions ~dir ~export ~record =
  let found = temporary "VERSION" in
  run ~what:"Asking Lean its version"
    (lean ~path:[] (Printf.sprintf "--version > %s" (quote found)));
  let versions =
    [
      "cmx-format " ^ Config.cmx_magic_number;
      "runtime "
      ^ digest_found
          ~dirs:
            (include_directories ()
            @ [ Misc.expand_directory Config.standard_library "+lean_runtime" ]
            )
          [ "lean_runtime" ^ Config.ext_lib ];
      "exporter "
      ^ Digest.to_hex
          (Digest.string
             (String.concat ""
                (List.map
                   (fun file -> Digest.file (export / file))
                   [ "LcnfExport.lean"; "LcnfInterface.lean" ])));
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
                  "%s/VERSION records another version of Lean, of the Lean \
                   runtime, of the exporter or of the format of .cmx files \
                   than this compiler has."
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
          "The Lean library %s was made by another version of Lean, of the \
           Lean runtime, of the exporter or of the format of .cmx files than \
           this compiler has (see %s/VERSION): make it again with \
           -lean-make-library."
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

let unit_of_module name =
  String.capitalize_ascii (String.concat "__" (String.split_on_char '.' name))

(* The files that the exporter made for a unit, [UNIT.deps] and [UNIT.lcnf],
   are looked up in a list of directories: the Lean directory with the cache;
   the directory of the output, those of -I and the library with a library. *)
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

(** The units that a unit depends on, as the exporter recorded them: first those
    of the modules with initialisers that Lean initialises before the unit's
    module, in the order of its imports, then the others that it refers to. *)
let dependencies ~search unit =
  List.filter_map
    (fun name ->
      if String.equal name "" then None else Some (unit_of_module name))
    (read_unit_file ~search unit ".deps")

(** The order in which the given units are archived, and so initialised: each
    after those among them that it depends on. It is a function of the set of
    units and of their dependencies only, not of the order in which they were
    compiled: the units are taken in alphabetical order, each preceded by its
    dependencies in the order of {!dependencies}. *)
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

(** Adds to the library units recorded in [dir] those of [units] that are new.
    Returns all of them, and whether the record changed. *)
let record_library_units ~dir units =
  let file = dir / "LIBRARY" in
  let recorded = read_lines file in
  let all = List.sort_uniq String.compare (recorded @ units) in
  let changed = not (List.equal String.equal recorded all) in
  if changed then write_lines file all;
  (all, changed)

(** Whether the unit has initialisers of its own to run. Lean runs those of
    every module that a program imports, so such a unit has to be linked even
    when no code refers to it. *)
let has_initialisers lines =
  List.exists
    (fun line ->
      String.starts_with ~prefix:"(init-order" line && String.contains line '"')
    lines

type main = { arguments : bool; exit_code : bool }

(* How a program runs the [main] of a Lean module, or [None] if the module
   declares none, in the words of the exporter (see [entryPoint] in
   LcnfInterface.lean): [none], or [args] or [no-args] then [exit-code] or
   [no-exit-code]. *)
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
        "%s: %S does not say how to run main (expected none, or args or \
         no-args then exit-code or no-exit-code)"
        file (String.concat " " words)

let words_of_main = function
  | None -> "none"
  | Some { arguments; exit_code } ->
      (if arguments then "args" else "no-args")
      ^ if exit_code then " exit-code" else " no-exit-code"

(* The exporter says how a program runs the [main] of each module that it
   exports in [UNIT.main], and always names the value for that declaration
   [main] in the interface of the unit. That the interface has a value of
   that name does not tell: in a module without [main] it is another
   declaration that has it, [Main] for one. *)
let read_main file =
  match read_lines file with
  | [ line ] -> main_of_words ~file (String.split_on_char ' ' line)
  | [] when not (Sys.file_exists file) ->
      fatal "%s is missing: the Lean exporter writes it for each module" file
  | _ -> fatal "%s: not one line, which is what the Lean exporter writes" file

(* The record of a unit made from a module of the user, not of Lean's
   libraries: in the Lean directory with the cache, beside the [.cmx] with a
   library. Once the unit is compiled, it holds the digests of the files
   made, the [.cmx] and the object file, and how to run the module's [main]:
   what is linked is checked against both files, because under -opaque two
   modules with different [main]s can have the same [.cmx]. *)
let digest file = Digest.to_hex (Digest.file file)

let write_record file ~output_prefix ~obj_ext main =
  write_lines file
    [
      "cmx " ^ digest (output_prefix ^ obj_ext);
      "object " ^ digest (output_prefix ^ Config.ext_obj);
      "main " ^ words_of_main main;
    ]

(* The units that Lean initialises before [unit] and that have initialisers
   of their own: a program with [unit] has to be linked with them, whether or
   not its code refers to them. *)
let initialised_imports ~search =
  let initialised = Hashtbl.create 16 in
  let has_initialisers unit =
    match Hashtbl.find_opt initialised unit with
    | Some result -> result
    | None ->
        let result = has_initialisers (read_unit_file ~search unit ".lcnf") in
        Hashtbl.add initialised unit result;
        result
  in
  fun unit ->
    let seen = Hashtbl.create 16 in
    let rec visit found unit =
      if Hashtbl.mem seen unit then found
      else (
        Hashtbl.add seen unit ();
        List.fold_left
          (fun found name ->
            let import = unit_of_module name in
            let found = visit found import in
            if has_initialisers import && not (List.mem import found) then
              import :: found
            else found)
          found
          (read_unit_file ~search unit ".deps"))
    in
    List.filter (fun import -> not (String.equal import unit)) (visit [] unit)

let with_required_units units f =
  Oxcaml_flags.lean_required_units := units;
  Fun.protect f ~finally:(fun () -> Oxcaml_flags.lean_required_units := [])

(* The first line of the interface that the exporter generates for a module
   (see [writeMli] in LcnfInterface.lean). *)
let interface_header components =
  let name =
    String.map
      (fun c -> if c = '"' || c = '*' || c = '{' then '?' else c)
      (String.concat "." components)
  in
  Printf.sprintf
    "(* The Lean module %s: interface generated by ocamlopt. Do not edit. *)"
    name

(* Fails if there is a hand-written interface for the Lean module of [file],
   beside it or where the interface of its unit would be: the driver would
   ignore it. *)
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

(* Compiles a unit from the interface and code that the exporter made, which
   are [source_prefix] with [.mli] and [.lcnf]. *)
let compile_unit compilers ~search ~source_prefix ~output_prefix unit =
  compilers.interface ~source_file:(source_prefix ^ ".mli") ~output_prefix;
  with_required_units (initialised_imports ~search unit) (fun () ->
      compilers.implementation ~source_file:(source_prefix ^ ".lcnf")
        ~output_prefix)

(* The lines of a file that a command that does [what] has to have made. *)
let read_made ~what file =
  if not (Sys.file_exists file) then
    fatal "%s is missing after %s, which makes it." file what;
  read_lines file

let elaborating ~file components =
  Printf.sprintf "%s: Lean's elaboration of the module %s" file
    (String.concat "." components)

let exporting ~file components =
  Printf.sprintf "%s: the export of the module %s from Lean" file
    (String.concat "." components)

(* Makes the exporter's own module, which it needs, in [dir]. *)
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

(* Compiles those of the units of Lean's libraries that the exporter put in
   [dir] that are not compiled yet, adds them to the record of the library
   units of [dir], and makes the archive of all of them again if it changed. *)
let compile_library_units compilers ~dir units =
  let search = [ dir ] in
  let compiled = ref false in
  let compile_if_missing unit =
    let output_prefix = dir / unit in
    if
      not
        (List.for_all
           (fun extension -> Sys.file_exists (output_prefix ^ extension))
           [ ".cmi"; compilers.obj_ext; Config.ext_obj ])
    then (
      compile_unit compilers ~search ~source_prefix:output_prefix ~output_prefix
        unit;
      compiled := true)
  in
  List.iter compile_if_missing units;
  let all_library_units, changed = record_library_units ~dir units in
  let archived_units = archive_order ~search all_library_units in
  (* The archive also holds the units that other programs needed: their
     object files may have been removed since. *)
  List.iter compile_if_missing archived_units;
  let archive = dir / ("lean_lib" ^ compilers.lib_ext) in
  if
    changed || !compiled
    || not
         (Sys.file_exists archive
         && Sys.file_exists (dir / ("lean_lib" ^ Config.ext_lib)))
  then (
    (* The archiver finds its inputs through the load path, which has not been
       set up if nothing was compiled above. *)
    Compmisc.init_path ();
    compilers.create_archive
      (List.map
         (fun unit -> explicit ((dir / unit) ^ compilers.obj_ext))
         archived_units)
      archive)

(* The digest of the interface [lean_from_lcnf.cmi] of the runtime that the
   link uses: the one beside the [lean_runtime] archive, given on the
   command line or found as the linker finds the one that the driver adds
   (in the load path, then in [+lean_runtime]). Never one found by its own
   name in the load path, which may be a project's module of that name. *)
let runtime_marker_crc ~lib_ext objects =
  let archive = "lean_runtime" ^ lib_ext in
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
              Misc.expand_directory Config.standard_library "+lean_runtime"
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
          Array.find_map
            (fun import ->
              if
                String.equal
                  (Compilation_unit.Name.to_string (Import_info.name import))
                  "Lean_from_lcnf"
              then Import_info.crc import
              else None)
            cmi.cmi_crcs
      | exception (Cmi_format.Error _ | Sys_error _ | End_of_file | Failure _)
        ->
          fatal
            "The Lean runtime archive %s has no readable lean_from_lcnf.cmi \
             beside it, which shows which units were made from Lean: install \
             the runtime with its interfaces."
            archive)

(* A unit made from Lean imports the runtime's interface Lean_from_lcnf,
   which is how the link recognises it: one of a project that comes first in
   the search path would make it pass for a unit of OxCaml. *)
let check_marker ~file ~output_prefix ~obj_ext ~lib_ext =
  let imported =
    match Compilenv.read_unit_info (output_prefix ^ obj_ext) with
    | info, _ ->
        List.find_map
          (fun import ->
            if
              String.equal
                (Compilation_unit.Name.to_string (Import_info.name import))
                "Lean_from_lcnf"
            then Import_info.crc import
            else None)
          info.Cmx_format.ui_imports_cmi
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
        "%s: Lean_from_lcnf is a module of the Lean runtime, but the one \
         imported is another (%s): a project must not have a module of that \
         name in the search path of a Lean compilation."
        file found

let lean_dir () = Option.value !Oxcaml_flags.lean_dir ~default:"_lean"

(* Compiles the module of [file] into the unit [unit] at [output_prefix] with
   the cache: what is made from Lean's libraries, and the files that the
   exporter makes for the module, go to the Lean directory. *)
let compile_with_cache compilers ~export ~file ~root ~components ~unit
    ~output_prefix =
  let dir = lean_dir () in
  claim_directory dir;
  check_versions ~dir ~export ~record:true;
  add_include_directory dir;
  List.iter add_include_directory [ "+unix"; "+lean_runtime" ];
  make_interface_olean ~dir ~export;
  let olean = List.fold_left ( / ) dir components ^ ".olean" in
  make_directory (Filename.dirname olean);
  (* Until the unit is compiled, its record says that it is not: the files
     of an earlier compilation are not linked with those of this one. *)
  let record = dir / (unit ^ ".user") in
  write_lines record [];
  run
    ~what:(elaborating ~file components)
    (lean ~path:[ dir ]
       (Printf.sprintf "%s --root=%s -o %s %s"
          (String.concat " " (List.rev_map quote !Oxcaml_flags.lean_options))
          (quote root) (quote olean) (quote file)));
  (* The exporter skips a module whose [.deps] file is there. *)
  let deps = dir / (unit ^ ".deps") in
  check_generated (dir / (unit ^ ".mli")) ~header:(interface_header components);
  if Sys.file_exists deps then Sys.remove deps;
  let main_file = dir / (unit ^ ".main") in
  if Sys.file_exists main_file then Sys.remove main_file;
  let export_what = exporting ~file components in
  run ~what:export_what
    (lean ~path:[ dir ]
       (Printf.sprintf "--run %s --closure %s %s"
          (quote (export / "LcnfExport.lean"))
          (quote dir)
          (quote (String.concat "." components))));
  let main = read_main main_file in
  compile_library_units compilers ~dir
    (List.filter
       (fun unit -> not (Sys.file_exists (dir / (unit ^ ".user"))))
       (read_made ~what:export_what (dir / "ORDER")));
  compile_unit compilers ~search:[ dir ] ~source_prefix:(dir / unit)
    ~output_prefix unit;
  check_marker ~file ~output_prefix ~obj_ext:compilers.obj_ext
    ~lib_ext:compilers.lib_ext;
  write_record record ~output_prefix ~obj_ext:compilers.obj_ext main

(* The files that Lean writes beside the [.olean] file of a module, with
   these extensions after the path of the module, for a file under [module]
   (Lean's module system), and reads when another module imports it. *)
let module_extensions = [ ".olean.server"; ".olean.private"; ".ir"; ".ir.sig" ]

(* Compiles the module of [file] against a library: the files of the module
   go beside [output_prefix], and nothing else is written but in a temporary
   directory. *)
let compile_with_library compilers ~library ~export ~file ~root ~components
    ~unit ~output_prefix =
  check_library library;
  check_versions ~dir:library ~export ~record:false;
  let output_dir = Filename.dirname output_prefix in
  let module_path = List.fold_left ( / ) output_dir components in
  (* What the command writes: the files of the unit, and those that Lean
     writes for the module, beside its [.olean] file. Paths are compared
     with symbolic links resolved, in their parents and in the files
     themselves, before anything is written. *)
  (* [resolved_path] drops [..] before it resolves links: an output path
     with [..] after a link to the library would escape the check. *)
  if List.mem ".." (String.split_on_char '/' output_prefix) then
    fatal
      "%s: the output %s has a .. component, which is not allowed with \
       -lean-library (a link before it could lead into the library): name the \
       output without .."
      file output_prefix;
  let library_path =
    match !realpath library with
    | resolved -> path_components resolved
    | exception _ -> resolved_path library
  in
  let unit_outputs =
    List.map (( ^ ) output_prefix)
      [ ".lcnf"; ".mli"; ".deps"; ".user"; ".cmi"; ".cmx"; Config.ext_obj ]
    @ (if !Clflags.binary_annotations then
         [ output_prefix ^ ".cmt"; output_prefix ^ ".cmti" ]
       else [])
    @ if !Clflags.keep_asm_file then [ output_prefix ^ ".s" ] else []
  in
  List.iter
    (fun output ->
      let rec below dir root =
        match (dir, root) with
        | _, [] -> true
        | d :: dir, r :: root -> String.equal d r && below dir root
        | [], _ :: _ -> false
      in
      if below (resolved_path output) library_path then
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
  List.iter add_include_directory
    [ library; output_dir; "+unix"; "+lean_runtime" ];
  (* The files that Lean writes for a file under [module] are outputs only
     with -lean-module. Without it, one that is there is not touched: it may
     be the user's, or left by a compilation of the file when it was under
     [module], which an importing module would read. *)
  let olean = module_path ^ ".olean" in
  let module_files = List.map (( ^ ) module_path) module_extensions in
  (if not !Oxcaml_flags.lean_module then
     match List.filter Sys.file_exists module_files with
     | [] -> ()
     | there ->
         fatal
           "%s: %s %s there, which Lean writes for a file under module (Lean's \
            module system) and reads when another module imports it; without \
            -lean-module it is not an output of this command, and is not \
            replaced. If it was left by an earlier compilation, remove it; if \
            the file is under module, give -lean-module."
           file (String.concat ", " there)
           (if List.length there = 1 then "is" else "are"));
  (* An output that is there is removed before anything is written, so that
     each is a new file: nothing is written through an existing name, which
     could be a hard link to a file of the library, say. *)
  List.iter
    (fun file -> if Sys.file_exists file then Sys.remove file)
    (unit_outputs
    @ (olean :: (if !Oxcaml_flags.lean_module then module_files else [])));
  (* Until the unit is compiled, its record says that it is not: the files
     of an earlier compilation are not linked with those of this one. *)
  let record = output_prefix ^ ".user" in
  write_lines record [];
  make_directory (Filename.dirname olean);
  run
    ~what:(elaborating ~file components)
    (lean ~path:search
       (Printf.sprintf "%s --root=%s -o %s %s"
          (String.concat " " (List.rev_map quote !Oxcaml_flags.lean_options))
          (quote root) (quote olean) (quote file)));
  (* What the command writes must follow from its command line: whether the
     file is under [module], which makes Lean write more files, is said by
     -lean-module and checked here. *)
  let is_module = List.for_all Sys.file_exists module_files in
  if is_module && not !Oxcaml_flags.lean_module then (
    (* They were not there before Lean wrote them. *)
    List.iter Sys.remove module_files;
    fatal
      "%s starts with module (Lean's module system), so Lean also wrote %s, \
       which another module that imports it needs. Give -lean-module, which \
       says that these files are among the outputs of the command."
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
          (quote (exported ^ ".lcnf"))
          (quote library)
          (String.concat " "
             (List.map (fun dir -> "--known " ^ quote dir) known))
          (quote (String.concat "." components))));
  let main = read_main (exported ^ ".main") in
  List.iter
    (fun extension ->
      ignore (read_made ~what:export_what (exported ^ extension) : string list);
      copy_file (exported ^ extension) (output_prefix ^ extension))
    [ ".lcnf"; ".mli"; ".deps" ];
  compile_unit compilers ~search ~source_prefix:output_prefix ~output_prefix
    unit;
  check_marker ~file ~output_prefix ~obj_ext:compilers.obj_ext
    ~lib_ext:compilers.lib_ext;
  write_record record ~output_prefix ~obj_ext:compilers.obj_ext main

(* What the driver cannot do with a Lean file is refused before anything is
   run or written. *)
(* -I-manifest and -H-manifest, whose entries the load path takes before
   directories: the driver checks the directories that Lean and OxCaml
   search for a module, and cannot check a manifest. *)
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
  match !Clflags.stop_after with
  | Some pass ->
      fatal
        "%s: -stop-after %s is not supported for Lean files, which are always \
         compiled to the end."
        file
        (Clflags.Compiler_pass.to_string pass)
  | None -> ()

(* The directories of -I, as the first Lean file of the command found them,
   and those that the compilations of Lean files of the command added, for
   the OxCaml files that follow them (in the order of [Clflags.include_dirs],
   the last added first). *)
let given_include_dirs = ref None
let added_include_dirs = ref []

let compile ~interface ~implementation ~create_archive ~obj_ext ~lib_ext file =
  check_supported file;
  let compilers =
    { interface; implementation; create_archive; obj_ext; lib_ext }
  in
  let root, components = module_components file in
  let unit = String.capitalize_ascii (String.concat "__" components) in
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
  (* A Lean file is compiled with the directories of -I and those that its
     own compilation adds: not those added for an earlier Lean file of the
     command, which would make Lean and the exporter look for modules
     there. The OxCaml files that follow it are compiled with all of them
     (the runtime, the Lean directory or library, and the directories of
     the Lean units compiled before), as the guide says. *)
  let given =
    match !given_include_dirs with
    | Some given -> given
    | None ->
        given_include_dirs := Some !Clflags.include_dirs;
        !Clflags.include_dirs
  in
  Clflags.include_dirs := given;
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
  let export = export_directory () in
  claim_directory dir;
  check_versions ~dir ~export ~record:true;
  List.iter add_include_directory [ dir; "+unix"; "+lean_runtime" ];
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
  if files = [] then
    fatal "-lean-deps prints the imports of .lean files: give at least one.";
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
  (* The program says what is wrong if it fails. *)
  if
    Ccomp.command
      (lean ~path:[]
         (Printf.sprintf "--run %s %s"
            (quote (export / "LcnfDeps.lean"))
            (String.concat " " (List.map quote files))))
    <> 0
  then raise (Compenv.Exit_with_status 2)

let check_flags ~inputs =
  let given flag = function Some (_ : string) -> [ flag ] | None -> [] in
  let fail_with_others flag ~why others =
    match others with
    | [] -> ()
    | other :: _ -> fatal "%s cannot be given with %s: %s." flag other why
  in
  (match !Oxcaml_flags.lean_make_library with
  | Some _ ->
      fail_with_others "-lean-make-library"
        ~why:"it makes a Lean library, and does nothing else"
        (given "-lean-dir" !Oxcaml_flags.lean_dir
        @ given "-lean-library" !Oxcaml_flags.lean_library
        @ if !Oxcaml_flags.lean_deps then [ "-lean-deps" ] else []);
      if inputs <> [] then
        fatal
          "-lean-make-library makes a Lean library and compiles nothing else: \
           give the files %s in another command."
          (String.concat " " inputs)
  | None ->
      if !Oxcaml_flags.lean_modules <> [] then
        fatal
          "-lean-modules only applies with -lean-make-library, which makes a \
           library of those modules.");
  fail_with_others "-lean-library"
    ~why:
      "they are two ways of compiling Lean files, against a library made \
       beforehand or with a Lean directory kept as a cache; give only one"
    (match !Oxcaml_flags.lean_library with
    | Some _ -> given "-lean-dir" !Oxcaml_flags.lean_dir
    | None -> []);
  if !Oxcaml_flags.lean_module && Option.is_none !Oxcaml_flags.lean_library then
    fatal
      "-lean-module only applies with -lean-library, where the outputs of a \
       command follow from its command line; with the Lean directory, the \
       files that Lean writes for a module go there."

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

(* The [.cmx] file that the linker takes for an object of its command line,
   if it is one: the linker finds a file that is not there in the load
   path. *)
let find_unit_file ~obj_ext file =
  if not (Filename.check_suffix file obj_ext) then None
  else try Some (Load_path.find file) with Not_found -> None

(* Two [.cmx] files of the link, one of which was compiled against another
   version of the other's unit, which the linker reports without naming the
   files. *)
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
  let unit_name (info : Cmx_format.unit_infos) =
    Compilation_unit.name_as_string info.ui_unit
  in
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
              match
                List.find_opt
                  (fun (_, other, _) -> String.equal (unit_name other) name)
                  units
              with
              | Some (other_file, _, crc) when not (String.equal crc expected)
                ->
                  fatal
                    "Cannot link %s with %s: %s was compiled against another \
                     version of unit %s than %s. Compile it again against %s, \
                     or link the %s.cmx that it was compiled against: the two \
                     may come from two directories that both have the unit."
                    file other_file file name other_file other_file name
              | Some _ | None -> ()))
        info.ui_imports_cmx)
    units

(* Whether a [.cmx] file is that of a unit made from Lean: it imports the
   interface of the runtime's Lean_from_lcnf, with its digest (not a module
   of the same name of a project),
   which every unit made from Lean does and no other unit needs to, and it
   is not a pack, which inherits the imports of its members and is taken
   like other units. *)
let imports_lean_from_lcnf ~marker file =
  match Compilenv.read_unit_info file with
  | info, _ -> (
      match info.Cmx_format.ui_defines with
      | _ :: _ :: _ -> false
      | [] | [ _ ] ->
          List.exists
            (fun import ->
              String.equal
                (Compilation_unit.Name.to_string (Import_info.name import))
                "Lean_from_lcnf"
              &&
              match (Import_info.crc import, marker) with
              | Some crc, Some runtime -> String.equal crc runtime
              | None, _ | _, None -> false)
            info.ui_imports_cmi)
  | exception (Compilenv.Error _ | Sys_error _) -> false

(* The [.cmx] file, as the linker finds it, and the unit, of a [.cmx] file
   that this compiler made from a Lean module, with how to run the module's
   [main], if its record says that the [.cmx] and the object file beside it
   are the files made. *)
let lean_unit ~record_of ~marker ~obj_ext file =
  match find_unit_file ~obj_ext file with
  | None -> None
  | Some file when not (imports_lean_from_lcnf ~marker file) -> None
  | Some file when not (Filename.check_suffix file obj_ext) ->
      (* Found through a manifest, which may name it otherwise. *)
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
             compiled, is missing. Compile the module again."
            file unit record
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
              "Cannot link %s: %s records how to run the Lean module of unit \
               %s as ocamlopt last compiled it, and %s and %s are not the \
               files that it made then. Compile the module again, and link the \
               files that this makes; compiling the .lcnf file of a Lean \
               module directly, which is for the driver and for tests only, \
               does not update %s."
              file record unit file object_file record
      | _ :: _ ->
          fatal
            "%s: not what ocamlopt writes (expected the lines cmx DIGEST, \
             object DIGEST and main, then how to run main)"
            record)

let check_link_flags ~linking =
  match !Oxcaml_flags.lean_task_fibers with
  | Some (_ : bool) when not linking ->
      fatal
        "-lean-task-fibers and -no-lean-task-fibers only apply when a program \
         is linked"
  | Some _ | None -> ()

(* The stack of a fiber, in words: that of the main stack unless the limit
   on stack size was raised. *)
let task_fiber_stack = "Xfiber_stack_size=1M"

let set_task_fibers () =
  match !Oxcaml_flags.lean_task_fibers with
  | Some false -> ()
  | Some true | None ->
      let given = !Clflags.ocamlrunparam in
      let is_set =
        List.exists
          (String.starts_with ~prefix:"Xfiber_stack_size=")
          (String.split_on_char ',' given)
      in
      if not is_set then
        Clflags.ocamlrunparam :=
          if String.equal given "" then task_fiber_stack
          else given ^ "," ^ task_fiber_stack

let link_inputs ~implementation ~obj_ext ~lib_ext objects =
  (* Where the records of the units made from Lean are, and the archive of
     the units of Lean's libraries. *)
  let record_of, lean_lib =
    match !Oxcaml_flags.lean_library with
    | None ->
        let dir = lean_dir () in
        ((fun ~prefix:_ unit -> dir / (unit ^ ".user")), dir)
    | Some library -> ((fun ~prefix _ -> prefix ^ ".user"), library)
  in
  Compmisc.init_path ();
  let found =
    let marker = runtime_marker_crc ~lib_ext objects in
    List.map
      (fun file -> (file, lean_unit ~record_of ~marker ~obj_ext file))
      objects
  in
  match List.filter_map snd found with
  | [] -> objects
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
          (* Nor is the program written in the library. *)
          let target =
            Option.value !Clflags.output_name
              ~default:Config.default_executable_name
          in
          let rec below dir root =
            match (dir, root) with
            | _, [] -> true
            | d :: dir, r :: root -> String.equal d r && below dir root
            | [], _ :: _ -> false
          in
          if
            below (resolved_path target)
              (match !realpath library with
              | resolved -> path_components resolved
              | exception _ -> resolved_path library)
          then
            fatal
              "The output %s would be in the Lean library %s, which is never \
               changed once complete: write it elsewhere."
              target library);
      List.iter add_include_directory [ lean_lib; "+unix"; "+lean_runtime" ];
      check_unit_versions ~obj_ext objects;
      set_task_fibers ();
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
            "lean_runtime" ^ lib_ext;
            explicit (lean_lib / ("lean_lib" ^ lib_ext));
          ]
      in
      let entry =
        match List.rev found with
        | (_, Some (file, unit, Some main)) :: _ ->
            let output_prefix = temporary ("Lean_main_of_" ^ unit) in
            let source_file = output_prefix ^ ".ml" in
            write_lines source_file (entry_point unit main);
            (* The interface of the unit is the one beside its [.cmx]: its
               directory is searched first, before the current directory and
               those of OCAMLPARAM (OxCaml searches the current directory
               first unless -nocwd, then the last of
               [Compenv.first_include_dirs], ..., the last of
               [Clflags.include_dirs], ...). *)
            let dir path : Clflags.include_dir =
              { path; cmx_guaranteed = false }
            in
            Misc.protect_refs
              [
                R (Clflags.no_cwd, true);
                R
                  ( Compenv.first_include_dirs,
                    !Compenv.first_include_dirs
                    @ (if !Clflags.no_cwd then []
                       else [ dir Filename.current_dir_name ])
                    @ [ dir (Filename.dirname file) ] );
              ]
              (fun () -> implementation ~source_file ~output_prefix);
            [ explicit (output_prefix ^ obj_ext) ]
        | (_, (None | Some (_, _, None))) :: _ | [] -> []
      in
      (* The libraries go first: OxCaml code before the first unit made from
         Lean can use them too. *)
      libraries @ objects @ entry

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
  | Not_owned of string
  | Not_a_lean_directory of string
  | Library_as_lean_dir of string
  | Missing_library of { dir : string; reason : string }
  | Library_not_a_directory of string
  | Incomplete_library of string
  | Not_a_directory of string
  | Not_an_export of string
  | Missing_export_file of { dir : string; unit : string option; file : string }
  | Unknown_dependency of { dir : string; unit : string; dependency : string }
  | Changed_units of string

exception Error of error

let lean_dir () =
  Option.value !Oxcaml_flags.Lean.dir ~default:Oxcaml_flags.Lean.default_dir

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
let not_owned dir = raise (Error (Not_owned dir))

let check_not_library dir =
  if is_library dir then raise (Error (Library_as_lean_dir dir))

(* [Sys.file_exists] is false for a path that cannot be reached, as it is
   for one that does not exist: a path below a file, or below a directory
   that the user cannot search. [Sys.is_directory] reports the error of the
   system. *)
let check_library dir =
  match Sys.is_directory dir with
  | true -> if not (is_library dir) then raise (Error (Incomplete_library dir))
  | false -> raise (Error (Library_not_a_directory dir))
  | exception Sys_error reason ->
      raise (Error (Missing_library { dir; reason }))

let check_owned dir =
  check_not_library dir;
  if not (is_owned dir) then raise (Error (Not_a_lean_directory dir))

let claim_directory dir =
  if not (Sys.file_exists dir) then (
    let parent = Filename.dirname dir in
    Compmisc.make_directory parent;
    (* The directory is created with the marker already in it, so that a
       concurrent compiler never sees it without the marker. *)
    let temporary =
      Filename.temp_dir ~temp_dir:parent ~perms:0o777 (Filename.basename dir)
        ".new"
    in
    Lean_paths.write_lines (temporary / owner_marker) owner_text;
    try Sys.rename temporary dir
    with Sys_error _ ->
      (* Another compiler created it first. *)
      Sys.remove (temporary / owner_marker);
      Sys.rmdir temporary);
  if not (Sys.is_directory dir) then raise (Error (Not_a_directory dir))
  else if is_owned dir then check_not_library dir
  else if Array.length (Sys.readdir dir) = 0 then
    Lean_paths.write_lines (dir / owner_marker) owner_text
  else not_owned dir

let library_archive = "lean_lib"

let archive_order ~search units =
  let units = List.sort_uniq String.compare units in
  let archived = Hashtbl.create 64 in
  List.iter (fun unit -> Hashtbl.replace archived unit false) units;
  let rec visit order unit =
    match Hashtbl.find_opt archived unit with
    | None | Some true -> order
    | Some false ->
        Hashtbl.replace archived unit true;
        unit
        :: List.fold_left visit order (Lean_records.dependencies ~search unit)
  in
  List.rev (List.fold_left visit [] units)

let record_library_units ~dir units =
  let file = dir / "LIBRARY" in
  let recorded = Lean_paths.read_lines file in
  let all = List.sort_uniq String.compare (recorded @ units) in
  let changed = not (List.equal String.equal recorded all) in
  if changed then Lean_paths.write_lines file all;
  (all, changed)

(* The file that lists the units of an export, and that is present once the
   export is complete. *)
let units_file = "UNITS"

(* The extensions of the files of each unit of an export: those that the
   exporter writes, and the interface, which the driver writes from the
   description of the interface (see [Lean_interface]). *)
let exporter_extensions = Lean_records.[ ext_lcnf; ".mli"; ext_deps; ext_main ]

(* Fails unless the export [dir] has each file of the exporter for each of
   [units]. A file of the exporter that is missing is otherwise read as an
   empty file. *)
let check_unit_files ~dir units =
  List.iter
    (fun unit ->
      List.iter
        (fun extension ->
          let file = dir / (unit ^ extension) in
          if not (Sys.file_exists file) then
            raise (Error (Missing_export_file { dir; unit = Some unit; file })))
        exporter_extensions)
    units

(* The units of the export [dir], whose file [ORDER] lists [order]: each unit
   with the units on which it depends directly, in the order of the archive.
   Fails if the exporter did not write one of its files for a unit, or if a
   unit depends on a unit that [order] does not list. *)
let units_in_order ~dir order =
  check_unit_files ~dir order;
  let search = [ dir ] in
  List.map
    (fun unit ->
      let dependencies = Lean_records.dependencies ~search unit in
      List.iter
        (fun dependency ->
          if not (List.mem dependency order) then
            raise (Error (Unknown_dependency { dir; unit; dependency })))
        dependencies;
      (unit, dependencies))
    (archive_order ~search order)

let units_line (unit, dependencies) =
  String.concat " " ((unit ^ ":") :: dependencies)

let write_units ~dir order =
  Lean_paths.write_lines (dir / units_file)
    (List.map units_line (units_in_order ~dir order))

let order_file = "ORDER"

let read_units dir =
  let file = dir / units_file in
  if not (Sys.file_exists file) then raise (Error (Not_an_export dir));
  List.iter
    (fun name ->
      let file = dir / name in
      if not (Sys.file_exists file) then
        raise (Error (Missing_export_file { dir; unit = None; file })))
    ([ owner_marker; Lean_records.version_file; order_file ]
    @ Lean_command.exporter_oleans);
  let units = units_in_order ~dir (Lean_paths.read_lines (dir / order_file)) in
  if
    not
      (List.equal String.equal
         (Lean_paths.read_lines file)
         (List.map units_line units))
  then raise (Error (Changed_units file));
  units

let copy_export ~exported ~dir units =
  List.iter
    (fun file ->
      Compmisc.make_directory (Filename.dirname (dir / file));
      Lean_paths.copy_file (exported / file) (dir / file))
    (List.concat_map
       (fun unit -> List.map (( ^ ) unit) exporter_extensions)
       units
    @ [ Lean_records.version_file; order_file; units_file ]
    @ Lean_command.exporter_oleans)

let mark_complete dir =
  Lean_paths.write_lines (dir / complete_marker)
    [ "This Lean library is complete, and is never changed." ]

let report_error_doc ppf = function
  | Not_owned dir ->
      Format_doc.fprintf ppf
        "The Lean directory %s (named by -lean-dir, by default _lean) has no \
         file %s to show that ocamlopt created it. ocamlopt writes, replaces \
         and removes files in that directory, so it does not use a directory \
         that may contain other files. Use -lean-dir to name a directory that \
         does not exist yet or is empty, or remove %s if it only contains \
         files that ocamlopt generated from Lean."
        dir owner_marker dir
  | Not_a_lean_directory dir ->
      Format_doc.fprintf ppf
        "The Lean directory %s (named by -lean-dir, by default _lean) does not \
         exist, or is not a directory in which ocamlopt has compiled Lean \
         files (it has no file %s). A link reads the units of Lean's libraries \
         that the compilations of the program wrote in their Lean directory. \
         Name that directory with -lean-dir. If the compilations were given \
         -lean-library, give the link the same option."
        dir owner_marker
  | Library_as_lean_dir dir ->
      Format_doc.fprintf ppf
        "The Lean directory %s (named by -lean-dir, by default _lean) is a \
         Lean library built by -lean-make-library, and libraries are never \
         changed. Pass it to -lean-library instead, or name another directory \
         with -lean-dir."
        dir
  | Missing_library { dir; reason } ->
      Format_doc.fprintf ppf
        "The Lean library %s (named by -lean-library) cannot be read (%s). \
         Name the library that the units of the program are compiled with. If \
         no library exists there, make one with -lean-make-library %s \
         -lean-modules M1,M2,..."
        dir reason dir
  | Library_not_a_directory dir ->
      Format_doc.fprintf ppf
        "The Lean library %s (named by -lean-library) is not a directory. Name \
         a library that -lean-make-library made."
        dir
  | Incomplete_library dir ->
      Format_doc.fprintf ppf
        "%s (named by -lean-library) is not a complete Lean library: it has no \
         file %s, which -lean-make-library writes last. If it is a Lean \
         directory, pass it to -lean-dir instead. Otherwise, remove it and \
         build it again with -lean-make-library %s -lean-modules M1,M2,..."
        dir complete_marker dir
  | Not_a_directory dir ->
      Format_doc.fprintf ppf
        "The Lean directory %s (named by -lean-dir) is not a directory" dir
  | Not_an_export dir ->
      Format_doc.fprintf ppf
        "%s is not a complete export of a Lean library: it has no file %s, \
         which -lean-export-library writes last. Make it with \
         -lean-export-library %s -lean-modules M1,M2,..."
        dir units_file dir
  | Missing_export_file { dir; unit; file } ->
      Format_doc.fprintf ppf
        "%s does not exist. It is a file %sthat -lean-export-library writes to \
         the export %s: make the export again."
        file
        (match unit with
        | Some unit -> Printf.sprintf "of the unit %s " unit
        | None -> "")
        dir
  | Unknown_dependency { dir; unit; dependency } ->
      Format_doc.fprintf ppf
        "The unit %s of the export %s depends on the unit %s, which %s/%s does \
         not list: the export was changed after -lean-export-library wrote it. \
         Make the export again."
        unit dir dependency dir order_file
  | Changed_units file ->
      Format_doc.fprintf ppf
        "%s does not list the units of %s with the units of their .lean-deps \
         files, as -lean-export-library wrote it: the export was changed. Make \
         the export again."
        file
        (Filename.dirname file / order_file)

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc

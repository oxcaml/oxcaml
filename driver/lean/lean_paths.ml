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
  | Not_below_root of { file : string; root : string }
  | Invalid_module_name of {
      file : string;
      name : string;
      unit : string;
      component : string;
    }
  | Ambiguous_module_name of { file : string; name : string; unit : string }
  | Reserved_module_root of { file : string; name : string; root : string }
  | Colon_in_name of { what : string; dir : string }
  | Two_spellings of { dir : string; upper : string; lower : string }
  | Manifest of string

exception Error of error

let read_lines file =
  if Sys.file_exists file then
    In_channel.with_open_text file In_channel.input_lines
  else []

let write_lines file lines =
  Misc.output_to_file_via_temporary file (fun _ out ->
      List.iter
        (fun line ->
          Out_channel.output_string out line;
          Out_channel.output_char out '\n')
        lines)

let copy_file source target =
  In_channel.with_open_bin source (fun source ->
      Out_channel.with_open_bin target (fun target ->
          Misc.copy_file source target))

(* A directory for files that are only used by this command, such as an entry
   point or the output of the exporter. It contains no subdirectories, and is
   removed when the command exits. *)
let temporary_directory =
  lazy
    (let dir = Filename.temp_dir "ocamlopt-lean" "" in
     at_exit (fun () -> Misc.remove_dir_contents dir);
     dir)

let temporary name = Lazy.force temporary_directory / name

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

let explicit file =
  if Filename.is_implicit file then Filename.current_dir_name / file else file

let runtime_dir = "+lean_runtime"
let runtime_archive = "lean_runtime"

(* The greatest number of symbolic links followed when resolving a path.
   Linux has the same limit. *)
let max_symbolic_links = 40

let rec resolve ~realpath ~readlink ~depth path =
  (* The parent is resolved first, so that a [..] after a link in it is
     not cancelled textually. *)
  let path =
    match realpath (Filename.dirname path) with
    | Some parent when Sys.file_exists (Filename.dirname path) ->
        parent / Filename.basename path
    | Some _ | None -> path
  in
  match List.rev (path_components path) with
  | [] -> []
  | leaf :: rev_parent -> (
      let parent = "/" ^ String.concat "/" (List.rev rev_parent) in
      let parent =
        match realpath parent with
        | Some resolved when Sys.file_exists parent -> path_components resolved
        | Some _ | None -> resolve ~realpath ~readlink ~depth parent
      in
      let full = "/" ^ String.concat "/" (parent @ [ leaf ]) in
      match readlink full with
      | Some target when depth < max_symbolic_links ->
          resolve ~realpath ~readlink ~depth:(depth + 1)
            (if Filename.is_relative target then
               Filename.concat (Filename.dirname full) target
             else target)
      | Some _ | None -> parent @ [ leaf ])

let resolved_path ~realpath ~readlink path =
  resolve ~realpath ~readlink ~depth:0 path

let real_path_components ~realpath ~readlink path =
  match realpath path with
  | Some resolved -> path_components resolved
  | None -> resolved_path ~realpath ~readlink path

let is_below path ~dir =
  Misc.Stdlib.List.is_prefix ~equal:String.equal dir ~of_:path

let module_components file =
  let base = Filename.remove_extension (Filename.basename file) in
  match !Oxcaml_flags.Lean.root with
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
      | None -> raise (Error (Not_below_root { file; root })))

let unit_of_components = Lcnf.unit_name_of_components
let ext_olean = ".olean"

(* The roots of the modules of the Lean toolchain, as units: the names of
   the directories and of the [.olean] files of its library directory. The
   compiler works with one toolchain (see [Lean_toolchain]), and a test
   compares this list with the library directory of that toolchain. *)
let toolchain_roots =
  [
    "Init";
    "Std";
    "Lean";
    "Lake";
    "LakeMain";
    "Leanc";
    "LeanChecker";
    "LeanExport";
    "LeanIR";
  ]

(* The roots that no module of the user can have: those of the toolchain and
   those of the modules of the exporter. Lean looks for all the modules of a
   root in the first directory of its search path that contains a file or a
   directory named after the root, and the library directory of the
   toolchain is the last directory of that path. The files of a user's
   module with one of these roots would therefore hide the modules of the
   toolchain or of the exporter, in this compilation and in every later one.
   Where the user's module has no file, as before its first compilation or
   after one that failed, a module that imports it would be given the module
   of the toolchain, and nothing would show it. *)
let reserved_roots = toolchain_roots @ [ "LcnfInterface"; "LcnfExport" ]

let has_root ~dir root =
  let path = dir / root in
  (Sys.file_exists path && Sys.is_directory path)
  || Sys.file_exists (path ^ ext_olean)

let has_reserved_root unit =
  List.exists
    (fun root ->
      String.equal unit root || String.starts_with ~prefix:(root ^ "__") unit)
    reserved_roots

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
        raise (Error (Invalid_module_name { file; name; unit; component })))
    components;
  let is_ambiguous component =
    String.starts_with ~prefix:"_" component
    || String.ends_with ~suffix:"_" component
    || Misc.Stdlib.String.is_substring component ~substring:"__"
  in
  if List.exists is_ambiguous components then
    raise (Error (Ambiguous_module_name { file; name; unit }));
  match components with
  | root :: _
    when List.exists
           (String.equal (String.capitalize_ascii root))
           reserved_roots ->
      raise
        (Error
           (Reserved_module_root
              { file; name; root = String.capitalize_ascii root }))
  | _ :: _ | [] -> ()

(* The extensions of the extra files that Lean writes beside the [.olean]
   file of a module, for a file under [module] (Lean's module system). Each
   extension follows the path of the module. Lean reads these files when
   another module imports the module. *)
let module_extensions =
  [ ext_olean ^ ".server"; ext_olean ^ ".private"; ".ir"; ".ir.sig" ]

(* The directories known to be on a file system that does not distinguish case.
   There, both names of a file of a unit exist whenever one does. A directory
   that contains a library has thousands of files, so it is not listed each time
   that a file is looked up. *)
let dirs_that_ignore_case = Hashtbl.create 8

let unit_file ~dir unit extension =
  let upper = unit ^ extension in
  let lower = String.uncapitalize_ascii upper in
  match (Sys.file_exists (dir / upper), Sys.file_exists (dir / lower)) with
  | false, false -> None
  | true, false -> Some (dir / upper)
  | false, true -> Some (dir / lower)
  | true, true ->
      if not (String.equal upper lower || Hashtbl.mem dirs_that_ignore_case dir)
      then (
        let entries = try Sys.readdir dir with Sys_error _ -> [||] in
        if Array.mem upper entries && Array.mem lower entries then
          raise (Error (Two_spellings { dir; upper; lower }));
        Hashtbl.replace dirs_that_ignore_case dir ());
      Some (dir / upper)

let check_no_colon ~what dir =
  if String.contains dir ':' then raise (Error (Colon_in_name { what; dir }))

let include_directories () =
  Compmisc.init_path ();
  let { Load_path.visible; hidden } = Load_path.get_paths () in
  List.map
    (fun ({ path; _ } : Clflags.include_dir) ->
      if String.equal path "" then Filename.current_dir_name else path)
    (visible @ hidden)

let add_include_directory path =
  if
    not
      (List.exists
         (fun (dir : Clflags.include_dir) -> String.equal dir.path path)
         !Clflags.include_dirs)
  then
    let dir : Clflags.include_dir = { path; cmx_guaranteed = false } in
    Clflags.include_dirs := dir :: !Clflags.include_dirs

let add_runtime_directories () =
  List.iter
    (fun dir ->
      if Sys.file_exists (Misc.expand_directory Config.standard_library dir)
      then add_include_directory dir)
    [ "+unix"; runtime_dir ]

(* Lean writes a component of a name that is not an identifier, such as one
   that starts with a digit, between French quotation marks. A component of
   the name of a module that the driver compiles contains neither a dot nor
   such a mark (see [check_module_name]). *)
let components_of_module name =
  let opening = "\u{ab}" and closing = "\u{bb}" in
  let unquoted component =
    if
      String.starts_with ~prefix:opening component
      && String.ends_with ~suffix:closing component
    then
      let quotes = String.length opening + String.length closing in
      String.sub component (String.length opening)
        (String.length component - quotes)
    else component
  in
  List.map unquoted (String.split_on_char '.' name)

let unit_of_module name = unit_of_components (components_of_module name)

let check_no_manifest what =
  match (!Clflags.include_manifests, !Clflags.hidden_include_manifests) with
  | [], [] -> ()
  | _ :: _, _ | _, _ :: _ -> raise (Error (Manifest what))

let report_error_doc ppf = function
  | Not_below_root { file; root } ->
      Format_doc.fprintf ppf
        "%s is not below the Lean root directory %s (named by -lean-root), and \
         the name of its module is its path below that directory: name with \
         -lean-root a directory that holds %s."
        file root file
  | Invalid_module_name { file; name; unit; component } ->
      Format_doc.fprintf ppf
        "%s: module %s maps to the OxCaml unit %s; expected each component of \
         the module name to consist of ASCII letters, digits, underscores and \
         apostrophes, and the first component to start with a letter, which %S \
         does not: rename the file or the directory."
        file name unit component
  | Ambiguous_module_name { file; name; unit } ->
      Format_doc.fprintf ppf
        "%s: module %s maps to the OxCaml unit %s, which could also be the \
         unit of another module; expected no component that starts or ends \
         with an underscore or contains two consecutive underscores: rename \
         the file or the directory."
        file name unit
  | Reserved_module_root { file; name; root } ->
      Format_doc.fprintf ppf
        "%s: module %s cannot be compiled, because the names of modules of the \
         Lean toolchain or of the exporter also start with %s. Lean would look \
         for those modules where the files of this module are written, and a \
         module that imports this one could be given the module of the \
         toolchain. Rename the module (the reserved first components are %s)."
        file name root
        (String.concat ", " reserved_roots)
  | Colon_in_name { what; dir } ->
      Format_doc.fprintf ppf
        "%s %s has a colon in its name, which LEAN_PATH cannot contain: Lean \
         would search other directories. Rename it, or name it through a link."
        what dir
  | Two_spellings { dir; upper; lower } ->
      Format_doc.fprintf ppf
        "%s contains both %s and %s, which are the two names that a file of \
         one unit can have: Lean and OxCaml could each use a different one. \
         Remove the one that is out of date."
        dir upper lower
  | Manifest what ->
      Format_doc.fprintf ppf
        "%s: -I-manifest and -H-manifest cannot be given when a Lean library \
         is made: an entry of a manifest could replace a file of a unit of the \
         library. The library is made from the modules of Lean's own \
         toolchain, and needs no search path."
        what

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc

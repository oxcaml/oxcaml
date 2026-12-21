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
  | Incomplete_module of { file : string; olean : string; missing : string }
  | Unlisted_cmx of { file : string; olean : string; found : string }
  | Links_failed of { file : string; script : string }

exception Error of error

let given () =
  match
    ( !Clflags.include_manifests,
      !Clflags.hidden_include_manifests,
      !Clflags.hidden_include_files )
  with
  | [], [], [] -> false
  | _ :: _, _, _ | _, _ :: _, _ | _, _, _ :: _ -> true

(* The names that the manifests of the command, the manifests that these
   include and the options -H-file give to files. The load path has no
   function that lists these names, and it reads a manifest of -H-manifest
   only when a file is not found elsewhere. The manifests are therefore read
   again here, for the names only: the file of a name is the one that
   [Load_path.find] returns. A line that the load path would reject lists no
   name. *)
let listed_names () =
  let root =
    Option.value
      (Sys.getenv_opt "MANIFEST_FILES_ROOT")
      ~default:Filename.current_dir_name
  in
  let read = Hashtbl.create 16 in
  let buffer = Buffer.create 16 in
  let rec names_of manifest =
    if Hashtbl.mem read manifest then []
    else (
      Hashtbl.add read manifest ();
      List.concat_map
        (fun line ->
          match
            Load_path.For_testing.split_and_unescape ~buffer (String.trim line)
          with
          | ("f" | "file") :: name :: _ -> [ name ]
          | [ ("m" | "manifest"); _; included ] -> names_of included
          | _ -> []
          | exception Load_path.For_testing.Parse_error _ -> [])
        (Lean_paths.read_lines (root / manifest)))
  in
  List.concat_map names_of
    (!Clflags.include_manifests @ !Clflags.hidden_include_manifests)
  @ List.map
      (fun (file : Clflags.hidden_include_file) -> file.basename)
      !Clflags.hidden_include_files

(* The extensions of the files that Lean reads for a module. *)
let olean_extensions = ".olean" :: Lean_paths.module_extensions

(* The extensions of the files of a unit that the exporter and the driver
   look up in directories (see [Lean_records.dependencies]). *)
let unit_extensions = [ Lean_records.ext_deps; Lean_records.ext_lcnf ]

(* The components of the name of the module, and the extension, of a file
   that a manifest names as a file that Lean reads for a module. *)
let module_file name =
  List.find_map
    (fun extension ->
      if not (Filename.check_suffix name extension) then None
      else
        let components =
          String.split_on_char '.' (Filename.chop_suffix name extension)
        in
        if List.exists (String.equal "") components then None
        else Some (components, extension))
    olean_extensions

let absolute path =
  if Filename.is_relative path then Sys.getcwd () / path else path

let rec remove_tree path =
  (* [Sys.remove] removes a link, including one to a directory, and fails on a
     directory. *)
  try Sys.remove path
  with Sys_error _ -> (
    try
      Array.iter (fun entry -> remove_tree (path / entry)) (Sys.readdir path);
      Sys.rmdir path
    with Sys_error _ -> ())

(* The greatest number of files that one command of the script links. *)
let links_per_command = 100

(* Creates the given links, each a pair of the path of the link and of its
   target. The compiler's library cannot reference [Unix.symlink], so the
   links are created by a shell script. The links of a directory whose names
   are those of their targets are created by one command for a number of
   them, since a process for each link would be slow. *)
let create_links ~file links =
  let module String_map = Misc.Stdlib.String.Map in
  let same_names, others =
    List.partition
      (fun (link, target) ->
        String.equal (Filename.basename link) (Filename.basename target))
      links
  in
  let by_directory =
    List.fold_left
      (fun by_directory (link, target) ->
        String_map.update (Filename.dirname link)
          (fun targets -> Some (target :: Option.value targets ~default:[]))
          by_directory)
      String_map.empty same_names
  in
  let rec commands dir targets =
    match targets with
    | [] -> []
    | _ :: _ ->
        let count = Int.min links_per_command (List.length targets) in
        let now, later = Misc.Stdlib.List.split_at count targets in
        Printf.sprintf "ln -s %s %s/ || exit 1"
          (String.concat " " (List.map Filename.quote now))
          (Filename.quote dir)
        :: commands dir later
  in
  let lines =
    List.concat_map
      (fun (dir, targets) -> commands dir targets)
      (String_map.bindings by_directory)
    @ List.map
        (fun (link, target) ->
          Printf.sprintf "ln -s %s %s || exit 1" (Filename.quote target)
            (Filename.quote link))
        others
  in
  List.iter
    (fun (link, _) -> Lean_paths.make_directory (Filename.dirname link))
    links;
  let script = Lean_paths.temporary "links.sh" in
  Lean_paths.write_lines script lines;
  let status =
    try Ccomp.command ("sh " ^ Filename.quote script) with Sys_error _ -> 127
  in
  if status <> 0 then raise (Error (Links_failed { file; script }))

let directory ~file ~components ~output_prefix ~obj_ext =
  let module String_set = Misc.Stdlib.String.Set in
  Compmisc.init_path ();
  let names =
    String_set.of_list
      (List.filter
         (fun name -> String.equal (Filename.basename name) name)
         (listed_names ()))
  in
  let find name =
    match Load_path.find name with
    | path -> Some (absolute path)
    | exception Not_found -> None
  in
  let dir = Filename.temp_dir "ocamlopt-lean-manifest" "" in
  at_exit (fun () -> remove_tree dir);
  Lean_paths.check_no_colon ~what:"The temporary directory" dir;
  let module_link components extension =
    List.fold_left ( / ) dir components ^ extension
  in
  (* The files that the compilation writes for its own module, under both
     names for those of the unit. *)
  let own_unit =
    let base = Filename.basename output_prefix in
    [ String.capitalize_ascii base; String.uncapitalize_ascii base ]
  in
  let is_own name =
    (match module_file name with
      | Some (listed, _) -> List.equal String.equal listed components
      | None -> false)
    || List.exists
         (fun extension ->
           List.exists
             (fun unit -> String.equal name (unit ^ extension))
             own_unit)
         unit_extensions
  in
  let own_links =
    let module_path =
      List.fold_left ( / ) (Filename.dirname output_prefix) components
    in
    List.map
      (fun extension ->
        (module_link components extension, absolute (module_path ^ extension)))
      olean_extensions
    @ List.map
        (fun extension ->
          ( dir / (Filename.basename output_prefix ^ extension),
            absolute (output_prefix ^ extension) ))
        unit_extensions
  in
  let listed_links =
    List.filter_map
      (fun name ->
        if is_own name then None
        else
          match (module_file name, find name) with
          | _, None -> None
          | Some (components, extension), Some target ->
              Some (module_link components extension, target)
          | None, Some target ->
              if List.exists (Filename.check_suffix name) unit_extensions then
                Some (dir / name, target)
              else None)
      (String_set.elements names)
  in
  (* The files of a module are listed together. *)
  String_set.iter
    (fun olean ->
      match module_file olean with
      | Some (components, ".olean")
        when (not (is_own olean)) && Option.is_some (find olean) -> (
          let unit = Lean_paths.unit_of_components components in
          let listed extension =
            List.exists
              (fun name ->
                String_set.mem name names && Option.is_some (find name))
              [ unit ^ extension; String.uncapitalize_ascii unit ^ extension ]
          in
          List.iter
            (fun extension ->
              if not (listed extension) then
                raise
                  (Error
                     (Incomplete_module
                        { file; olean; missing = unit ^ extension })))
            (unit_extensions @ [ ".cmi" ]);
          if not (listed obj_ext) then
            match Load_path.find_normalized (unit ^ obj_ext) with
            | found -> raise (Error (Unlisted_cmx { file; olean; found }))
            | exception Not_found -> ())
      | Some _ | None -> ())
    names;
  create_links ~file (own_links @ listed_links);
  dir

let report_error_doc ppf = function
  | Incomplete_module { file; olean; missing } ->
      Format_doc.fprintf ppf
        "%s: a manifest lists %s, the file of a Lean module, and no manifest \
         lists %s, a file of the unit of that module. The files of a module \
         are listed together: add an entry for it (its name can also start \
         with a lower-case letter)."
        file olean missing
  | Unlisted_cmx { file; olean; found } ->
      Format_doc.fprintf ppf
        "%s: a manifest lists %s, the file of a Lean module, and no manifest \
         lists the .cmx file of the unit of that module, which OxCaml finds in \
         a directory (%s). Lean and OxCaml could each use a different \
         compilation of the module: add an entry for the .cmx file, or do not \
         search that directory."
        file olean found
  | Links_failed { file; script } ->
      Format_doc.fprintf ppf
        "%s: creating the links to the files of the Lean modules that the \
         manifests list failed (sh %s)."
        file script

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc

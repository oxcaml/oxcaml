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
  | Lean_not_found of { what : string; executable : string }
  | Lean_failed of { what : string; status : int; command : string }
  | Exporter_not_found of { files : string list; candidates : string list }
  | Missing_output of { file : string; what : string }
  | Exporter_link_failed of { link : string; reason : string }
  | Unsupported_lean_option of { option : string }

exception Error of error

(* The exit status of [command]. The shell exits with status 127 when it
   cannot find the executable, in which case [Ccomp.command] raises
   [Sys_error]. *)
let command_status command =
  match Ccomp.command command with
  | status -> status
  | exception Sys_error _ -> 127

(* Every command that the driver runs is a call to Lean. *)
let lean_not_found ~what =
  let executable = !Oxcaml_flags.Lean.executable in
  raise (Error (Lean_not_found { what; executable }))

(* The command that runs Lean with [arguments], and with its standard output
   redirected to [stdout] if given. Lean looks up the modules imported by a
   module in the directories of [path]. If the executable is given with a
   directory, that directory comes first in PATH: a [lean] that the command
   runs is looked up there first. For a bare command name, PATH is left
   unchanged. The exporter does not run [lean]. It reads Lean's libraries in
   the toolchain of the executable that runs it. *)
let lean_command ~path ?stdout arguments =
  let executable = !Oxcaml_flags.Lean.executable in
  let search =
    if
      Filename.is_implicit executable
      && String.equal (Filename.basename executable) executable
    then ""
    else
      Printf.sprintf "PATH=%s:\"$PATH\" "
        (Filename.quote (Filename.dirname executable))
  in
  Printf.sprintf "%sLEAN_PATH=%s %s" search
    (Filename.quote (String.concat ":" path))
    (Filename.quote_command executable ?stdout arguments)

let run_lean ~what ~path ?stdout arguments =
  let command = lean_command ~path ?stdout arguments in
  match command_status command with
  | 0 -> ()
  | 127 -> lean_not_found ~what
  | status -> raise (Error (Lean_failed { what; status; command }))

(* The modules that the exporter imports, each after the modules that it
   imports. *)
let exporter_modules =
  [
    "LcnfExport.Sexp";
    "LcnfInterface";
    "LcnfExport.KnownValues";
    "LcnfExport.Basic";
    "LcnfExport.ClosedTerms";
    "LcnfExport.Rerun";
    "LcnfExport.Lower";
    "LcnfExport.ToSexp";
    "LcnfExport.InitOrderExceptions";
    "LcnfExport.CastExceptions";
    "LcnfExport.Casts";
    "LcnfExport.Proofs";
    "LcnfExport.InitOrder";
    "LcnfExport.ExportModule";
    "LcnfExport.ImportClosure";
  ]

let module_file name =
  List.fold_left ( / ) "" (String.split_on_char '.' name) ^ ".lean"

let exporter_files = "LcnfExport.lean" :: List.map module_file exporter_modules

let exporter_oleans =
  List.map
    (fun name ->
      Filename.remove_extension (module_file name) ^ Lean_paths.ext_olean)
    exporter_modules

(* The exporter of the installation of the compiler comes first. A directory
   of -I can hold the exporter of another compiler, whose output this
   compiler would then read. The directories of -I are for a compiler that
   has no exporter in its standard library, as the compiler of the build
   tree is. *)
let export_directory ?(files = exporter_files) () =
  let installed = Config.standard_library / "lean_export" in
  let candidates =
    installed
    :: List.map
         (fun ({ path; _ } : Clflags.include_dir) ->
           Misc.expand_directory Config.standard_library path)
         (List.rev !Clflags.include_dirs)
  in
  match
    List.find_opt
      (fun dir -> List.for_all (fun file -> Sys.file_exists (dir / file)) files)
      candidates
  with
  | Some dir -> dir
  | None -> raise (Error (Exporter_not_found { files; candidates }))

(* The roots of the modules that the exporter imports, other than those of
   Lean's libraries. *)
let exporter_roots = [ "LcnfExport"; "LcnfInterface" ]

let has_exporter_root dir =
  List.exists (fun root -> Lean_paths.has_root ~dir root) exporter_roots

(* The library for which the directory of links was made, and the
   directory. A command has one library. *)
let exporter_links = ref None

let exporter_modules_directory ~symlink ~library =
  match !exporter_links with
  | Some (linked, dir) when String.equal linked library -> dir
  | Some _ | None ->
      let dir = Filename.temp_dir "ocamlopt-lean-exporter" "" in
      (* [Sys.remove] removes a link, including a link to a directory. *)
      at_exit (fun () ->
          try
            Array.iter (fun name -> Sys.remove (dir / name)) (Sys.readdir dir);
            Sys.rmdir dir
          with Sys_error _ -> ());
      Lean_paths.check_no_colon ~what:"The temporary directory" dir;
      let absolute =
        if Filename.is_relative library then Sys.getcwd () / library
        else library
      in
      (* The entries of the library by which Lean finds each root. *)
      List.iter
        (fun root ->
          List.iter
            (fun name ->
              let target = absolute / name and link = dir / name in
              if Sys.file_exists target then
                Result.iter_error
                  (fun reason ->
                    raise (Error (Exporter_link_failed { link; reason })))
                  (symlink ~target ~link))
            [ root; root ^ Lean_paths.ext_olean ])
        exporter_roots;
      exporter_links := Some (library, dir);
      dir

let read_made ~what file =
  if not (Sys.file_exists file) then
    raise (Error (Missing_output { file; what }));
  Lean_paths.read_lines file

let elaborating ~file components =
  Printf.sprintf "%s: Lean's elaboration of the module %s" file
    (String.concat "." components)

(* Whether [option] is one argument of the form -Dname=value, with a name that
   is not empty. *)
let sets_lean_option option =
  String.starts_with ~prefix:"-D" option
  &&
  match String.index_from_opt option 2 '=' with
  | Some equals -> equals > 2
  | None -> false

(* No other code reads [Oxcaml_flags.Lean.options], so no argument reaches
   Lean without this check. *)
let lean_options () =
  let options = List.rev !Oxcaml_flags.Lean.options in
  if not !Oxcaml_flags.Lean.allow_unsupported_options then
    List.iter
      (fun option ->
        if not (sets_lean_option option) then
          raise (Error (Unsupported_lean_option { option })))
      options;
  options

let elaborate ~file ~components ~path ~root olean =
  run_lean
    ~what:(elaborating ~file components)
    ~path
    (lean_options () @ [ "--root=" ^ root; "-o"; olean; file ])

let run_exporter ~what ~path ~export arguments =
  let allow_casts =
    if !Oxcaml_flags.Lean.allow_unsafe_casts then [ "--allow-unsafe-casts" ]
    else []
  in
  run_lean ~what ~path
    (("--run" :: (export / "LcnfExport.lean") :: allow_casts) @ arguments)

let exporting ~file components =
  Printf.sprintf "%s: the export of the module %s from Lean" file
    (String.concat "." components)

let compile_exporter_modules ~dir ~export =
  List.iter2
    (fun name olean ->
      let file = module_file name in
      let olean = dir / olean in
      if not (Sys.file_exists olean) then begin
        Compmisc.make_directory (Filename.dirname olean);
        run_lean
          ~what:(Printf.sprintf "Compiling the exporter's %s into %s" file dir)
          ~path:[ dir ]
          [ "--root=" ^ export; "-o"; olean; export / file ]
      end)
    exporter_modules exporter_oleans

let print_imports files =
  let export = export_directory ~files:[ "LcnfDeps.lean" ] () in
  (* The program reports its own errors. *)
  match
    command_status
      (lean_command ~path:[] ("--run" :: (export / "LcnfDeps.lean") :: files))
  with
  | 0 -> ()
  | 127 -> lean_not_found ~what:"-lean-deps"
  | _ -> raise (Compenv.Exit_with_status 2)

let report_error_doc ppf = function
  | Lean_not_found { what; executable } ->
      Format_doc.fprintf ppf
        "%s failed: the Lean executable %s was not found. Install Lean and add \
         it to PATH, or name the executable with -lean."
        what executable
  | Lean_failed { what; status; command } ->
      (* The command is printed on a line of its own. *)
      Format_doc.pp_print_string ppf
        (Printf.sprintf "%s failed (exit status %d). The command was:\n  %s"
           what status command)
  | Exporter_not_found { files; candidates } ->
      Format_doc.fprintf ppf
        "Cannot find %s, the Lean tools of ocamlopt, in %s: add -I DIR for a \
         directory that has them, or install them again."
        (String.concat " and " files)
        (String.concat ", " candidates)
  | Missing_output { file; what } ->
      Format_doc.fprintf ppf
        "%s is missing after %s, which should have created it." file what
  | Exporter_link_failed { link; reason } ->
      Format_doc.fprintf ppf
        "The symbolic link %s cannot be created (%s). A directory that is \
         searched for Lean modules contains a directory or an .olean file \
         named LcnfExport or LcnfInterface, as the modules of ocamlopt's \
         exporter are. The driver then creates links to the compiled modules \
         of the exporter in the Lean library, so that Lean finds these first."
        link reason
  | Unsupported_lean_option { option } ->
      Format_doc.fprintf ppf
        "-leanopt %s: -leanopt accepts only an argument of the form \
         -Dname=value, which sets an option of Lean. \
         -lean-allow-unsupported-options passes every argument to Lean. The \
         driver can then no longer tell which compilation of a module a unit \
         contains, and a program can have the code of two compilations of one \
         module."
        option

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc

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

(* The exit status of [command]. The shell exits with status 127 when it
   cannot find the executable, in which case [Ccomp.command] raises
   [Sys_error]. *)
let command_status command =
  match Ccomp.command command with
  | status -> status
  | exception Sys_error _ -> 127

(* Every command that the driver runs is a call to Lean. *)
let lean_not_found ~what =
  Compenv.fatalf
    "%s failed: the Lean executable %s was not found. Install Lean and add it \
     to PATH, or name the executable with -lean."
    what
    !Oxcaml_flags.lean_executable

(* The command that runs Lean with [arguments], and with its standard output
   redirected to [stdout] if given. Lean looks up the modules imported by a
   module in the directories of [path]. The exporter locates Lean's libraries
   by running [lean], so the directory of the executable must be in PATH. *)
let lean_command ~path ?stdout arguments =
  let executable = !Oxcaml_flags.lean_executable in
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
  | status ->
      Compenv.fatalf "%s failed (exit status %d). The command was:\n  %s" what
        status command

let exporter_files = [ "LcnfExport.lean"; "LcnfInterface.lean" ]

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
      Compenv.fatalf
        "Cannot find %s, the Lean tools of ocamlopt, in %s: add -I DIR for a \
         directory that has them, or install them again."
        (String.concat " and " files)
        (String.concat ", " candidates)

let read_made ~what file =
  if not (Sys.file_exists file) then
    Compenv.fatalf "%s is missing after %s, which should have created it." file
      what;
  Lean_paths.read_lines file

let elaborating ~file components =
  Printf.sprintf "%s: Lean's elaboration of the module %s" file
    (String.concat "." components)

let elaborate ~file ~components ~path ~root olean =
  run_lean
    ~what:(elaborating ~file components)
    ~path
    (List.rev !Oxcaml_flags.lean_options
    @ [ "--root=" ^ root; "-o"; olean; file ])

let run_exporter ~what ~path ~export arguments =
  run_lean ~what ~path ("--run" :: (export / "LcnfExport.lean") :: arguments)

let exporting ~file components =
  Printf.sprintf "%s: the export of the module %s from Lean" file
    (String.concat "." components)

let make_interface_olean ~dir ~export =
  if not (Sys.file_exists (dir / "LcnfInterface.olean")) then
    run_lean
      ~what:
        (Printf.sprintf "Compiling the exporter's LcnfInterface.lean into %s"
           dir)
      ~path:[ dir ]
      [
        "--root=" ^ export;
        "-o";
        dir / "LcnfInterface.olean";
        export / "LcnfInterface.lean";
      ]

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

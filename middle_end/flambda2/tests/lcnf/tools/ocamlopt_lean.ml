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

(* Runs the compiler of the build on Lean code: ocamlopt_lean ARGUMENT... is
   ocamlopt.opt with the options below, then the arguments. Every command of the
   tests of the Lean backend that compiles or links Lean code runs the compiler
   through this program, so that the options that such a command needs are
   stated once.

   The compiler is the ocamlopt.opt of the first directory of the path that also
   has the Lean runtime beside it, in ../lib/ocaml/lean_runtime, as an installed
   compiler has. Under dune, that is the directory in which the compiler and the
   libraries of the build are staged for installation. The standard library of
   the build is not staged there (dune sets OCAMLLIB), so the directories of the
   unix library, of the Lean runtime and of the exporter are given with -I. The
   driver looks for the exporter in the directories of -I before the standard
   library. Dune stages a file as a symbolic link, and Lean rejects a source
   file that is outside its root directory once links are resolved, so the
   directory given for the exporter is the one that contains its files
   themselves.

   Lean is the executable named by LEAN, by default lean.

   Dune runs a rule in a sandbox that contains the dependencies of the rule. The
   rules that use a Lean library depend on the file LIBRARY.key and not on the
   library itself (see gen_dune.ml). An argument LIBRARY for which that file
   exists is replaced by the path of the library in the build directory. *)

let ( / ) = Filename.concat

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline ("ocamlopt_lean: " ^ message);
      exit 2)
    fmt

let compiler_name = "ocamlopt.opt"

let libraries_beside dir = Filename.dirname dir / "lib" / "ocaml"

let bin =
  let path = Option.value (Sys.getenv_opt "PATH") ~default:"" in
  match
    List.find_opt
      (fun dir ->
        Sys.file_exists (dir / compiler_name)
        && Sys.file_exists (libraries_beside dir / "lean_runtime"))
      (String.split_on_char ':' path)
  with
  | Some dir -> dir
  | None ->
    fail
      "no directory of the path has %s and, beside it, \
       ../lib/ocaml/lean_runtime: build the compiler first"
      compiler_name

let compiler = bin / compiler_name

let library name =
  let dir = libraries_beside bin / name in
  if not (Sys.file_exists dir)
  then fail "the compiler %s has no directory %s" compiler dir;
  dir

let exporter =
  Filename.dirname (Unix.realpath (library "lean_export" / "LcnfExport.lean"))

(* -heap-reduction-threshold -1 is a workaround, to be removed once the driver
   counts the threshold from the start of each unit. The compiler compacts its
   heap after each unit once it has allocated 500 MB since it started. A command
   that compiles the units of a Lean library does so after every unit, and
   spends most of its time in the collector. *)
let options =
  [ "-experimental-lean";
    "-I";
    library "unix";
    "-I";
    library "lean_runtime";
    "-I";
    exporter;
    "-lean";
    Option.value (Sys.getenv_opt "LEAN") ~default:"lean";
    "-heap-reduction-threshold";
    "-1" ]

(* The directory in which the rule would run if it had no sandbox: for
   BUILD/.sandbox/DIGEST/DIR, it is BUILD/DIR. *)
let directory_outside_sandbox =
  lazy
    (let rec find outside = function
       | ".sandbox" :: _digest :: dir -> List.rev_append outside dir
       | component :: rest -> find (component :: outside) rest
       | [] -> List.rev outside
     in
     String.concat "/" (find [] (String.split_on_char '/' (Sys.getcwd ()))))

let outside_sandbox argument =
  if Sys.file_exists (argument ^ ".key")
  then Lazy.force directory_outside_sandbox / argument
  else argument

let () =
  let arguments = List.map outside_sandbox (List.tl (Array.to_list Sys.argv)) in
  Unix.execv compiler (Array.of_list ((compiler :: options) @ arguments))

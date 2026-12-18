(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Sebastien Hinderer, projet Gallium, INRIA Paris            *)
(*                                                                        *)
(*   Copyright 2018 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Locations of directories in the OCaml source tree *)

open Ocamltest_stdlib

let srcdir =
  if Options.no_ocamlsrcdir then "@OCAML@"
  else Sys.getenv_with_default_value "OCAMLSRCDIR" Ocamltest_config.ocamlsrcdir

let startup_directory = Sys.getcwd ()

let srcdir_path p =
  match Options.file_override (String.concat "/" p) with
  | Some p ->
     if Filename.is_relative p then
       Filename.concat startup_directory p
     else
       p
  | None ->
     Filename.make_path (srcdir :: p)

(* Without a source directory, a dune rule can provide only paths that
   [srcdir_path] makes, through [-override]. A path that a test builds from
   [${ocamlsrcdir}] must not look like one of those: unless it is overridden
   itself, the variable is then a name under the placeholder that no rule
   provides. That makes a test unavailable when such a path is a whole word
   of a command, a copied file or a [file-exists] path. *)
let srcdir_variable =
  match Options.file_override "" with
  | None when Options.no_ocamlsrcdir ->
     Filename.make_path [srcdir; "@OCAMLSRCDIR@"]
  | Some _ | None -> srcdir_path []

let stdlib = srcdir_path ["stdlib"]

let libunix = srcdir_path ["otherlibs"; "unix"]

let toplevel = srcdir_path ["toplevel"]

let runtime = srcdir_path ["runtime"]

let tools = srcdir_path ["tools"]

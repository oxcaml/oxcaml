(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** Running Lean and the exporter, which is a Lean program (see [lean/tools]).
    Every command that the driver runs is a call to Lean. *)

type error =
  | Lean_not_found of { what : string; executable : string }
  | Lean_failed of { what : string; status : int; command : string }
  | Exporter_not_found of { files : string list; candidates : string list }
  | Missing_output of { file : string; what : string }

exception Error of error

val report_error : Format.formatter -> error -> unit

val run_lean :
  what:string -> path:string list -> ?stdout:string -> string list -> unit
(** [run_lean ~what ~path ?stdout arguments] runs Lean with [arguments], for the
    step of the compilation described by [what], and with its standard output
    redirected to [stdout] if given. Lean looks up the modules imported by a
    module in the directories of [path]. If Lean fails, the failure is reported
    after the output of Lean. *)

val elaborate :
  file:string ->
  components:string list ->
  path:string list ->
  root:string ->
  string ->
  unit
(** [elaborate ~file ~components ~path ~root olean] elaborates the module of
    [file], whose name has the components [components], with Lean, which writes
    the [.olean] file [olean]. The options of [-leanopt] are passed to Lean. *)

val exporter_files : string list
(** The source files of the exporter, which Lean runs: [LcnfExport.lean] and the
    files of the modules that it imports. *)

val exporter_oleans : string list
(** The [.olean] files of the modules that the exporter imports, relative to the
    directory into which {!compile_exporter_modules} compiles them. *)

val export_directory : ?files:string list -> unit -> string
(** The directory containing the exporter, which is a Lean program. This is
    either one of the include directories or the directory in which the exporter
    is installed. It is the first such directory that contains [files], by
    default {!exporter_files}. *)

val compile_exporter_modules : dir:string -> export:string -> unit
(** Compiles into [dir] each module that the exporter imports, unless it has
    been compiled already. *)

val run_exporter :
  what:string -> path:string list -> export:string -> string list -> unit
(** [run_exporter ~what ~path ~export arguments] runs the exporter of the
    directory [export] with [arguments], as {!run_lean} does. With
    [-lean-allow-unsafe-casts], the exporter does not check the casts of the
    modules that it exports. *)

val exporting : file:string -> string list -> string
(** The description of the export of the module of a file, whose name has the
    given components. *)

val read_made : what:string -> string -> string list
(** [read_made ~what file] returns the lines of [file], which the command
    described by [what] must have created. *)

val print_imports : string list -> unit
(** Prints the Lean modules imported by each of the given [.lean] files, as
    described for [-lean-deps]. *)

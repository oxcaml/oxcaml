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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Running Lean and the exporter, which is a Lean program (see [lean/tools]).
    Every command that the driver runs is a call to Lean. *)

(** The errors of the commands that run Lean. [what] describes what the command
    was run for. *)
type error =
  | Lean_not_found of { what : string; executable : string }
      (** The command that runs the Lean executable [executable] ends with
          status 127, with which the shell reports that it does not find the
          executable. *)
  | Lean_failed of { what : string; status : int; command : string }
      (** [command], the command that runs Lean, ends with [status], which is
          neither 0 nor 127. It is the status of the shell, which did not run
          Lean if [status] is 126. *)
  | Exporter_not_found of { files : string list; candidates : string list }
      (** None of the directories [candidates] contains all of [files], which
          are source files of the Lean programs that the driver runs. *)
  | Missing_output of { file : string; what : string }
      (** [file] does not exist after the command described by [what], which
          must create it. *)
  | Exporter_link_failed of { link : string; reason : string }
      (** The symbolic link [link] of {!exporter_modules_directory} cannot be
          created. [reason] is the system's description of the error. *)
  | Unsupported_lean_option of { option : string }
      (** [option], an argument of [-leanopt], is not of the form
          [-Dname=value], and [-lean-allow-unsupported-options] is not given. *)

exception Error of error
(** Raised by the functions of this module when a command that runs Lean fails,
    when a file that they need is missing, when a symbolic link of
    {!exporter_modules_directory} cannot be created, or when an argument of
    [-leanopt] is refused. {!print_imports} raises [Compenv.Exit_with_status 2]
    instead when its program fails with a status other than 127, since that
    program reports its own errors. *)

val report_error : Format.formatter -> error -> unit
(** Prints the message of an error, for the user of the compiler. The driver
    prints the same message when {!Error} is raised. *)

val run_lean :
  what:string -> path:string list -> ?stdout:string -> string list -> unit
(** [run_lean ~what ~path ?stdout arguments] runs Lean with [arguments], for the
    step of the compilation described by [what], and with its standard output
    redirected to [stdout] if given. Lean looks up the modules imported by a
    module in the directories of [path]. If Lean fails, the failure is reported
    after the output of Lean. *)

val lean_options : unit -> string list
(** The arguments of [-leanopt], in the order of the command line. The function
    fails unless each is one argument of the form [-Dname=value], with a name
    that is not empty, or [-lean-allow-unsupported-options] is given. Any other
    argument can change the files that Lean reads and writes, on which the
    records of the driver rely. This function is the only reader of the
    arguments, so that none reaches Lean unchecked. *)

val elaborate :
  file:string ->
  components:string list ->
  path:string list ->
  root:string ->
  string ->
  unit
(** [elaborate ~file ~components ~path ~root olean] elaborates the module of
    [file], whose name has the components [components], with Lean, which writes
    the [.olean] file [olean]. The arguments of [-leanopt] are passed to Lean,
    and to no other run of Lean. They are those of {!lean_options}, which checks
    them. *)

val exporter_files : string list
(** The source files of the exporter, which Lean runs: [LcnfExport.lean] and the
    files of the modules that it imports. *)

val exporter_oleans : string list
(** The [.olean] files of the modules that the exporter imports, relative to the
    directory into which {!compile_exporter_modules} compiles them. *)

val export_directory : ?files:string list -> unit -> string
(** The directory containing the exporter, which is a Lean program. This is the
    directory in which the exporter is installed, in the standard library of the
    compiler, or else one of the include directories, in their order. It is the
    first such directory that contains [files], by default {!exporter_files}.
    The include directories serve a compiler that is not installed. An installed
    compiler never takes the exporter of another compiler from one of them. *)

val compile_exporter_modules : dir:string -> export:string -> unit
(** Compiles into [dir] each module that the exporter imports, unless it has
    been compiled already. *)

val has_exporter_root : string -> bool
(** Whether Lean could take the modules that the exporter imports from the given
    directory: the directory contains a directory or an [.olean] file named
    after one of their roots, [LcnfExport] and [LcnfInterface] (see
    {!Lean_paths.has_root}). The directory of the sources of the exporter is
    such a directory, and so is a Lean library, which has the compiled modules.
    No module of the user has one of these roots (see
    {!Lean_paths.check_module_name}). *)

val exporter_modules_directory :
  symlink:(target:string -> link:string -> (unit, string) result) ->
  library:string ->
  string
(** A temporary directory in which Lean finds the compiled modules of the
    exporter that are in the Lean library [library], and nothing else. It
    contains a symbolic link to each entry of the library by which Lean finds a
    root of these modules. When this directory is the first of the search path
    of Lean, the modules that the exporter imports are those of the library,
    whatever the directories that follow contain. The directory is created on
    the first call, and is removed when the command exits. [symlink] is
    [Unix.symlink] (see {!Lean_frontend.compile}). *)

val run_exporter :
  what:string -> path:string list -> export:string -> string list -> unit
(** [run_exporter ~what ~path ~export arguments] runs the exporter of the
    directory [export] with [arguments], as {!run_lean} does. With
    [-lean-allow-unsafe-casts], the exporter checks neither the casts nor the
    proofs of the modules that it exports. *)

val exporting : file:string -> string list -> string
(** The description of the export of the module of a file, whose name has the
    given components. *)

val read_made : what:string -> string -> string list
(** [read_made ~what file] returns the lines of [file], which the command
    described by [what] must have created. *)

val print_imports : string list -> unit
(** Prints the Lean modules imported by each of the given [.lean] files, as
    described for [-lean-deps]. *)

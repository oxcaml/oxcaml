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

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** The files of Lean modules that the manifests of the load path list.

    The options [-I-manifest], [-H-manifest] and [-H-file] name files, where
    [-I] and [-H] name directories. Lean looks for the [.olean] file of a module
    in the directories of [LEAN_PATH], and the exporter and the driver look for
    the files of a unit in directories too. For a compilation whose load path
    has such options, the driver therefore creates a directory of symbolic links
    to the files of Lean modules that they list. Lean, the exporter and the
    driver search that directory in place of the directories of the load path.
    Each link points to the file that [Load_path.find] returns for the name, so
    Lean and OxCaml use the same file for a name. *)

(** The errors of the directory of links. [file] is the Lean source being
    compiled. *)
type error =
  | Incomplete_module of { file : string; olean : string; missing : string }
      (** A manifest or an option [-H-file] lists [olean], the [.olean] file of
          a module, and neither lists [missing], a file of the unit of that
          module. *)
  | Unlisted_cmx of { file : string; olean : string; found : string }
      (** A manifest or an option [-H-file] lists [olean], the [.olean] file of
          a module, and neither lists the [.cmx] file of the unit of that
          module. OxCaml finds that file in a directory, as [found]. *)
  | Link_failed of { file : string; link : string; reason : string }
      (** The symbolic link [link] cannot be created. [reason] is the system's
          description of the error. *)

exception Error of error
(** Raised by {!directory}. *)

val report_error : Format.formatter -> error -> unit
(** Prints the message of an error, for the user of the compiler. The driver
    prints the same message when {!Error} is raised. *)

val given : unit -> bool
(** Whether the load path of the command has files named by [-I-manifest],
    [-H-manifest] or [-H-file]. *)

val directory :
  symlink:(target:string -> link:string -> (unit, string) result) ->
  file:string ->
  components:string list ->
  output_prefix:string ->
  obj_ext:string ->
  string
(** [directory ~symlink ~file ~components ~output_prefix ~obj_ext] creates the
    directory of links for the compilation of the Lean source [file] to
    [output_prefix], and returns its path. [components] is the name of the
    module of [file]. The directory is removed when the command exits, but not
    when a signal ends the command.

    [symlink] is [Unix.symlink], which cannot be referenced from the compiler's
    library. It returns the system's description of the error if the call fails,
    and the function then fails with the name of the link and that description.

    A manifest names the [.olean] file of the module [A.B] as [A.B.olean], and
    the files that Lean writes beside it for a file under [module] in the same
    way ([A.B.olean.server], [A.B.olean.private], [A.B.ir] and [A.B.ir.sig]).
    The link to such a file is at the path of the module ([A/B.olean]), where
    Lean looks for it. A manifest names the files [.lean-deps] and [.lcnf] of a
    unit as OxCaml names the files of a unit ([A__B.lean-deps] or
    [a__B.lean-deps]), and the link has that name. Entries of both kinds can be
    hidden entries.

    The directory also has links to the files that the compilation itself writes
    for its module and reads back. These are the [.olean] file and the files
    beside it, which are written below the directory of [output_prefix], and the
    files [.lean-deps] and [.lcnf] at [output_prefix]. An entry of a manifest
    with the name of one of them is ignored.

    The function fails if a manifest lists the [.olean] file of a module without
    the files [.lean-deps], [.lcnf] and [.cmi] of its unit. It also fails if no
    manifest lists the [.cmx] file of that unit, whose extension is [obj_ext],
    and OxCaml finds one in a directory.

    These checks concern the names that the manifests list. They do not show
    that OxCaml reads the listed files: a visible directory of the load path
    comes before a hidden entry of a manifest. The files that Lean, the driver
    and OxCaml find for a module are compared afterwards with the record of the
    compilation of the module (see {!Lean_records.check_imported_units}). *)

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

(** The files that the driver reads and writes besides those of OxCaml: the
    versions recorded in a Lean directory or library, the files that the
    exporter writes for a unit, and the record of a unit compiled from one of
    the user's modules. *)

type error =
  | Version_mismatch of {
      dir : string;
      found : string list;
      expected : string list;
    }
  | Library_version_mismatch of string
  | Export_version_mismatch of string
  | Invalid_main_word of {
      file : string;
      word : string;
      set : string;
      unset : string;
    }
  | Invalid_main of { file : string; words : string list }
  | Missing_main of string
  | Malformed_main of string
  | Same_unit of {
      file : string;
      name : string;
      other : string;
      unit : string;
      mli : string;
    }
  | Not_generated of { mli : string; header : string }
  | Hand_written_interface of { file : string; mli : string; cmi : string }
  | Unreadable_runtime_archive of string
  | Runtime_archive_without_marker of string
  | Foreign_lean_from_lcnf of { file : string; found : string }
  | Missing_unit_file of {
      unit : string;
      name : string;
      listed : string option;
      search : string list;
    }

exception Error of error

val report_error : Format.formatter -> error -> unit

(** {2 Versions} *)

val check_versions : dir:string -> export:string -> record:bool -> unit
(** The contents of [dir] depend on the version of Lean, on the Lean runtime and
    the exporter, on the compiler and on the format of [.cmx] files. The format
    is identified by its magic number, which is the same for all versions of
    this compiler that can read each other's files. If [record] is true, these
    versions are recorded in [dir] unless they have been already. The function
    fails if [dir] records other versions. [export] is the directory of the
    exporter. *)

val version_file : string
(** The name of the file of a Lean directory, a library or an export that
    records these versions. *)

val check_export_versions : dir:string -> export:string -> lean:bool -> unit
(** Fails unless the export [dir], written by [-lean-export-library], records
    the versions of this compiler, as described for {!check_versions}. The
    version of Lean is compared only if [lean] is true, since Lean must then be
    run. *)

val find_lean_from_lcnf : Import_info.t list -> Import_info.t option
(** Returns the import of the runtime's interface [Lean_from_lcnf] among the
    given imports, if there is one. *)

val import_lean_from_lcnf : unit -> bool
(** Records that the unit being compiled imports the runtime's interface
    [Lean_from_lcnf], as every unit compiled from Lean does. When the record of
    the unit's compilation is missing, including under [-opaque], the digest of
    this interface tells the linker that the unit's [.cmx] file was compiled
    from Lean. Returns false if the interface is not on the load path. *)

val runtime_archive_marker :
  archive:string -> Cmx_format.library_infos -> string
(** The digest of the interface [Lean_from_lcnf] that the units of the runtime
    import, as recorded by the archive [archive] of the runtime, whose contents
    are given. The function fails if the archive does not record that interface,
    in which case it is not the Lean runtime. *)

val runtime_marker_crc : lib_ext:string -> string option
(** The digest of the interface [Lean_from_lcnf] of the runtime that the driver
    adds to a link, as the [lean_runtime] archive records it (see
    {!runtime_archive_marker}). The archive is located as the linker would
    locate it (in the load path, then in [+lean_runtime]). The result is [None]
    if there is no such archive. The interface is never looked up by its own
    name in the load path, where it could be a project's module of the same
    name. *)

val check_marker :
  file:string ->
  output_prefix:string ->
  obj_ext:string ->
  lib_ext:string ->
  unit
(** Fails unless the unit at [output_prefix], compiled from [file], imports the
    runtime's interface [Lean_from_lcnf]. A unit compiled from Lean imports that
    interface, which is how the link recognises it. If a project's module of
    that name came first in the search path, the unit would be taken for an
    OxCaml unit. *)

(** {2 The files of the exporter} *)

val ext_lcnf : string
(** The extension of the code that the exporter writes for a unit. *)

val ext_deps : string
(** The extension of the dependencies that the exporter writes for a unit (see
    {!dependencies}). *)

val ext_main : string
(** The extension of the file in which the exporter describes how to run the
    [main] of a unit (see {!read_main}). *)

val dependencies : search:string list -> string -> string list
(** The units on which a unit depends, as recorded by the exporter. First come
    the units of the modules with initialisers that Lean initialises before the
    unit's module, in the order of its imports. Then come the other units to
    which it refers.

    The files generated by the exporter for a unit are looked up in the
    directories [search]. Without -lean-library, this is the Lean directory.
    With -lean-library, it is the directory of the output, the directories of
    the load path (see {!Lean_paths.include_directories}), then the library. In
    each directory, the name of a file can have either spelling (see
    {!Lean_paths.unit_file}). The function fails if the file of the unit is in
    none of the directories. *)

val initialised_imports : search:string list -> string -> string list
(** [initialised_imports ~search unit] returns the units with their own
    initialisers that Lean initialises before [unit]. A program containing
    [unit] must be linked with them, whether or not its code refers to them. The
    files of the units are looked up as for {!dependencies}. The function reads
    the files [.lean-deps] and [.lcnf] of every unit on which [unit] depends,
    directly or through other units, and fails if one of them is not found. *)

type main
(** How a program runs the [main] of a Lean module. *)

val arguments : main -> bool
(** Whether [main] takes the arguments of the program. *)

val exit_code : main -> bool
(** Whether [main] returns an exit code. *)

val main_of_words : file:string -> string list -> main option
(** Parses the words with which the exporter describes how a program runs the
    [main] of a Lean module (see [entryPoint] in LcnfInterface.lean). The words
    are either [none], if the module declares no [main], or [args] or [no-args]
    followed by [exit-code] or [no-exit-code]. Returns [None] in the first case.
    [file] is the file that contains the words. *)

val read_main : string -> main option
(** Reads the file [UNIT.lean-main]. For each module that it exports, the
    exporter records in [UNIT.lean-main] how a program runs the module's [main].
    In the interface of the unit, the value for that declaration is always named
    [main]. A value named [main] in the interface does not show that the module
    declares [main], since in a module without [main] another declaration, such
    as [Main], can have that name. *)

(** {2 Interfaces} *)

val check_generated :
  string -> file:string -> unit:string -> components:string list -> unit
(** [check_generated mli ~file ~unit ~components] fails if [mli], the interface
    in the Lean directory of the unit of the module of [file], was not generated
    for that module. The exporter would overwrite it. An interface generated for
    another module shows that the two modules have the same unit. Among the
    names that the exporter accepts, this is the case of two names that differ
    only in the case of their first letter. *)

val check_no_interface :
  file:string -> components:string list -> output_prefix:string -> unit
(** Fails if there is a hand-written interface for the Lean module of [file],
    either beside the file or at the output prefix of its unit. The driver would
    otherwise ignore that interface. *)

(** {2 Records of units}

    The record of a unit compiled from one of the user's modules, as opposed to
    a module of Lean's libraries. The record is kept in the Lean directory
    without -lean-library, and beside the [.cmx] file with it. Once the unit is
    compiled, the record contains the digests of the generated [.cmx] and object
    files, and describes how to run the module's [main]. The files being linked
    are checked against both digests, because under -opaque two modules with
    different [main]s can have the same [.cmx] file. *)

val ext_record : string
(** The extension of the record of a unit. *)

val ext_unit_record : string
(** The extension of the record of a unit of Lean's libraries that
    [-lean-library-unit] compiled from an export. *)

val unit_record :
  exported:string ->
  cmi:string ->
  cmx:string ->
  object_file:string ->
  string ->
  string list
(** The lines of the record of a unit of the export [exported] whose compiled
    files are [cmi], [cmx] and [object_file]. The first line identifies the
    files of the export from which the unit was compiled, by a digest of its
    [VERSION] file and of the [.lcnf] and [.mli] files of the unit. The others
    are the digests of the compiled files. *)

val digest : string -> string
(** The digest of a file, as written in a record. *)

val clear_record : string -> unit
(** Empties a record. The record of a unit stays empty until the unit is
    compiled, so that the files of an earlier compilation are not linked with
    those of this one. *)

val write_record :
  string -> output_prefix:string -> obj_ext:string -> main option -> unit
(** [write_record file ~output_prefix ~obj_ext main] writes to [file] the record
    of the unit compiled at [output_prefix], whose module has the [main]
    described by [main]. *)

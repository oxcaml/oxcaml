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

(** The directories that contain the units compiled from Lean's libraries: the
    Lean directory of [-lean-dir], which the driver uses as a cache, and the
    libraries built by [-lean-make-library], which are never changed. An export,
    written by [-lean-export-library], contains the units of a library before
    they are compiled. *)

(** The errors of the directories that this module checks. A constructor with
    one string has the path of the directory, unless its comment says otherwise.
*)
type error =
  | Not_owned of string
      (** A compilation is given a Lean directory that is not empty, and that
          has no file that marks it as one that the driver created or found
          empty. *)
  | Not_a_lean_directory of string
      (** A link is given a Lean directory that has no file that marks it as one
          that the driver created or found empty. A link does not create the
          Lean directory, so the path can also name an empty directory, a file
          that is not a directory, or nothing. *)
  | Library_as_lean_dir of string
      (** The Lean directory is a complete Lean library. *)
  | Missing_library of { dir : string; reason : string }
      (** The directory [dir] of [-lean-library] does not exist, or cannot be
          reached. [reason] is the error of the system. *)
  | Library_not_a_directory of string
      (** The path of [-lean-library] names a file that is not a directory. *)
  | Incomplete_library of string
      (** The directory of [-lean-library] is not a complete Lean library. *)
  | Not_a_directory of string
      (** The path of the Lean directory names a file that is not a directory.
      *)
  | Not_an_export of string
      (** The directory has no file [UNITS], so it is not a complete export. *)
  | Missing_export_file of { dir : string; unit : string option; file : string }
      (** The export [dir] lacks [file], which [-lean-export-library] writes.
          [unit] is the unit of the file, if it is a file of a unit. *)
  | Unknown_dependency of { dir : string; unit : string; dependency : string }
      (** The unit [unit] of the export [dir] depends on the unit [dependency],
          which the file [ORDER] of the export does not list. *)
  | Changed_units of string
      (** The file [UNITS] of an export, whose path is given, is not the file
          that {!write_units} writes for the units of [ORDER]. *)

exception Error of error
(** Raised by the functions of this module when a directory is not as they
    require. *)

val report_error : Format.formatter -> error -> unit
(** Prints the message of an error, for the user of the compiler. The driver
    prints the same message when {!Error} is raised. *)

val lean_dir : unit -> string
(** The Lean directory, as given by [-lean-dir]. *)

val claim_directory : string -> unit
(** Creates [dir] if it does not exist. Otherwise fails unless the driver
    created [dir] or found it empty, or finds it empty now, and [dir] is not a
    Lean library. The driver marks a directory that it creates or finds empty.
    [dir] is the directory of [-lean-dir], of a new library or of a new export.
    The function does not check that [dir] can be written. *)

val check_owned : string -> unit
(** Fails unless the driver created the given Lean directory, or found it empty,
    and the directory is not a Lean library. A link calls this function. It does
    not create or mark the directory, as {!claim_directory} does. *)

val check_not_library : string -> unit
(** Fails if the given directory is a Lean library. A library is never changed,
    so it cannot be used as the directory of -lean-dir, to which units are
    added. *)

val is_library : string -> bool
(** Whether the given directory is a complete Lean library. *)

val check_library : string -> unit
(** Fails unless the given directory is a complete Lean library. *)

val mark_complete : string -> unit
(** Marks the given Lean library as complete. The library is never changed
    afterwards. *)

val library_archive : string
(** The name of the archive of the units compiled from Lean's libraries, in the
    Lean directory or the Lean library, without its extension. *)

val record_library_units : dir:string -> string list -> string list * bool
(** Adds the new units among the given units to the record of library units in
    [dir]. Returns all the recorded units, and whether the record changed. *)

val archive_order : search:string list -> string list -> string list
(** The order in which the given units are archived, and hence initialised. Each
    unit comes after those of the given units on which it depends. The order
    depends only on the set of units and their dependencies, not on the order in
    which they were compiled. The units are visited in alphabetical order, each
    preceded by its dependencies in the order returned by
    {!Lean_records.dependencies}. *)

val write_units : dir:string -> string list -> unit
(** [write_units ~dir units] writes the file [UNITS] of the export [dir], whose
    units are [units]. The file has one line for each unit, in the order of
    {!archive_order}: the unit, a colon, and the units on which it depends
    directly, each preceded by a space. The file is written last, and marks the
    export as complete. The function fails if the exporter did not write one of
    its files for one of the units, or if a unit depends on a unit that is not
    one of [units]. *)

val read_units : string -> (string * string list) list
(** The units of the given export, each with the units on which it depends
    directly, in the order of the file [UNITS]. Every dependency is one of the
    units.

    The export is checked against itself, since a library must not be built from
    an export that was changed. The function fails if the directory has no file
    [UNITS], or lacks a file that [-lean-export-library] writes: the file that
    marks the directory as created by the driver, the record of the versions,
    the file [ORDER], a compiled module of the exporter, or a file of the
    exporter for a unit of [ORDER]. It also fails if a unit depends on a unit
    that [ORDER] does not list, or if [UNITS] is not the file that
    {!write_units} writes for the units of [ORDER]. *)

val copy_export : exported:string -> dir:string -> string list -> unit
(** [copy_export ~exported ~dir units] copies into the library [dir] the files
    that [-lean-export-library] wrote to the export [exported], whose units are
    [units]. These are the files of the exporter for each unit, the record of
    the versions, the lists of units, and the compiled modules of the exporter.
    The file that marks [dir] as created by the driver is not copied:
    {!claim_directory} writes it. *)

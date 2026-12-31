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

(** The link of a program that contains units compiled from Lean. *)

val enabled : unit -> bool
(** Whether support for Lean is enabled, by [-experimental-lean] or by a
    universe of experimental features that contains it. *)

(** The errors of a link that has units compiled from Lean, and of the output of
    any link with [-lean-library]. [file] and [other_file] are files of the
    link: [.cmx] files, unless the comment of the constructor says otherwise.
    [record] is the record ([.lean-user]) of the unit of [file], which was
    compiled from Lean. *)
type error =
  | Not_enabled of string
      (** The file of this name is a [.cmx] file or an archive with code that
          was compiled from Lean, and support for Lean is not {!enabled}. *)
  | Task_fibers_not_enabled
      (** [-lean-task-fibers] is given, and support for Lean is not {!enabled}.
      *)
  | Inconsistent_units of { file : string; other_file : string; unit : string }
      (** [file] was compiled against another version of the unit [unit] than
          that of [other_file]. *)
  | Missing_record of {
      file : string;
      unit : string;
      record : string;
      with_library : bool;
    }
      (** [record] does not exist. [unit] is the unit of [file]. [with_library]
          is whether [-lean-library] is given. *)
  | Unfinished_record of { file : string; record : string; unit : string }
      (** [record] is empty: the last compilation of the Lean module of [unit],
          the unit of [file], did not finish. *)
  | Stale_record of {
      file : string;
      record : string;
      unit : string;
      object_file : string;
    }
      (** [file] and [object_file], the object file of the same unit, are not
          the files that [record] records for [unit], the unit of [file], or
          [object_file] does not exist. [object_file] is beside [file], unless
          the load path gives [file] without its extension: the load path then
          gives [object_file] too. *)
  | Malformed_record of string
      (** The record of this name does not have the lines of a record. *)
  | Output_in_library of { output : string; library : string }
      (** The program [output] would be in [library], the Lean library of
          [-lean-library]. *)
  | Unlisted_companion of { file : string; found : string; name : string }
      (** The load path gives [found], which lacks the extension [.cmx], for
          [file], a file of the command that was compiled from Lean, and does
          not give [name], the record or the object file of the same unit. *)
  | Other_compilation of { file : string; other_file : string; unit : string }
      (** [file] was compiled against another compilation of the Lean module of
          [unit] than the one that produced [other_file]. *)
  | Two_compilations of { file : string; other_file : string; unit : string }
      (** [file] and [other_file] were compiled against two compilations of the
          Lean module of [unit]. *)
  | No_compilation of { file : string; record : string; unit : string }
      (** [record] does not identify the compilation of [unit], the unit of
          [file]. The record is incomplete, or another version of the compiler
          wrote it. *)
  | Not_compiled_from_lean of {
      file : string;
      other_file : string;
      unit : string;
    }
      (** [file] was compiled against the Lean module of [unit], and
          [other_file], which defines [unit], was not compiled from Lean. *)
  | No_runtime of string
      (** The file of this name is a [.cmx] file that was compiled from Lean, or
          an archive with a unit that was, and the link has no Lean runtime. *)
  | Other_runtime of { file : string; runtime : string }
      (** [file], a [.cmx] file or an archive, imports the interface
          [Lean_from_lcnf] under another digest than the one that [runtime], the
          Lean runtime of the link, records, or [runtime] records none. *)

exception Error of error
(** Raised by {!link_inputs}. *)

val report_error : Format.formatter -> error -> unit
(** Prints the message of an error, for the user of the compiler. The driver
    prints the same message when {!Error} is raised. *)

val link_inputs :
  realpath:(string -> string option) ->
  readlink:(string -> string option) ->
  compile_entry_point:(source_file:string -> output_prefix:string -> unit) ->
  obj_ext:string ->
  lib_ext:string ->
  string list ->
  string list
(** Returns the files from which to link an executable, given the files on the
    command line, as described for {!Lean_frontend.link_inputs}.
    [compile_entry_point] compiles the generated unit that runs [main]. The
    caller initialises the load path before the call. If the function adds
    directories to the search path, it initialises the load path again. *)

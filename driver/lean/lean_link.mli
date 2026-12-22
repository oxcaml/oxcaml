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

(** The link of a program that contains units compiled from Lean. *)

type error =
  | Inconsistent_units of { file : string; other_file : string; unit : string }
  | Missing_record of {
      file : string;
      unit : string;
      record : string;
      with_library : bool;
    }
  | Unfinished_record of { file : string; record : string; unit : string }
  | Stale_record of {
      file : string;
      record : string;
      unit : string;
      object_file : string;
    }
  | Malformed_record of string
  | Output_in_library of { output : string; library : string }
  | Unlisted_companion of { file : string; found : string; name : string }
  | Other_compilation of { file : string; other_file : string; unit : string }
  | Two_compilations of { file : string; other_file : string; unit : string }
  | No_compilation of { file : string; record : string; unit : string }
  | Not_compiled_from_lean of {
      file : string;
      other_file : string;
      unit : string;
    }
  | No_runtime of string
  | Other_runtime of { file : string; runtime : string }

exception Error of error

val report_error : Format.formatter -> error -> unit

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

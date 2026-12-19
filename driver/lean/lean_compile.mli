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

(** Native compilation of files of Lean's LCNF code. *)

type error =
  | Not_native
  | Stop_after of string
  | Print_types
  | Interface_not_found of string
  | Marker_not_found

exception Error of Location.t * error

type lcnf_to_cmm =
  ppf_dump:Format.formatter ->
  prefixname:string ->
  machine_width:Target_system.Machine_width.t ->
  keep_symbol_tables:bool ->
  compilation_unit:Compilation_unit.t ->
  source_file:string ->
  runtime_field:(string -> int option) ->
  imported_unit:(string -> Compilation_unit.t) ->
  Cmm.phrase list * Lambda.main_module_block_format
(** The type of [Flambda2.lcnf_to_cmm], which the compiler's library cannot
    reference. *)

val implementation :
  (module Compiler_owee.Unix_intf.S) ->
  lcnf_to_cmm:lcnf_to_cmm ->
  source_file:string ->
  output_prefix:string ->
  unit
(** Compiles the LCNF file [source_file] to the [.cmx] file and the object file
    of the unit of [output_prefix]. The compiled interface of the unit must
    exist. Raises {!Error}, reported at [source_file], if the file cannot be
    compiled with the options of the command. *)

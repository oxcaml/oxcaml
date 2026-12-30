(******************************************************************************
 *                                  OxCaml                                    *
 *                               Jane Street                                  *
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

(** Encodes the [".debug_fdo_metadata"] section for a compilation unit. For each
    function, this module records the addresses of instrumented instructions and
    exception handlers so a profile decoder can attribute sampled branches to
    FDO counters. See [Fdo_metadata_format] for the format. *)

(** The metadata of one compilation unit, accumulated function by function. *)
type t

(** If [record_names] is [true], also record position names for readable decoder
    output. *)
val create : record_names:bool -> t

(** The metadata of one function, from [begin_function] to [end_function]. *)
type function_metadata

(** Start recording a function starting at [start]. If an entry annotation is
    given, also record its body hash and entry counters. *)
val begin_function :
  t ->
  start:Asm_targets.Asm_label.t ->
  Fdo_annotation.Entry.t option ->
  function_metadata

val add_branch :
  function_metadata ->
  Asm_targets.Asm_label.t ->
  taken:Fdo_annotation.t ->
  fallthrough:Fdo_annotation.t ->
  unit

val add_call :
  function_metadata ->
  Asm_targets.Asm_label.t ->
  return_address:Asm_targets.Asm_label.t ->
  Fdo_counter.t ->
  unit

val add_tail_call :
  function_metadata -> Asm_targets.Asm_label.t -> Fdo_counter.t -> unit

val add_indirect_jump :
  function_metadata ->
  Asm_targets.Asm_label.t ->
  target:Asm_targets.Asm_label.t ->
  taken:Fdo_annotation.t ->
  unit

val add_handler : function_metadata -> Asm_targets.Asm_label.t -> unit

val end_function : function_metadata -> finish:Asm_targets.Asm_label.t -> unit

(** Emit the unit's [".debug_fdo_metadata"] section if anything was recorded. *)
val emit_section : t -> unit

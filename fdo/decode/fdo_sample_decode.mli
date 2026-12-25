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

(** Decodes LBR samples against an executable's FDO metadata. *)

(** The metadata, indexed by address. *)
type t

val create : Fdo_metadata_decode.t -> t

(** Decodes one sample ([branches], most recent first) and calls [f] on each
    counted stack. A counted stack is a counter of the metadata followed by the
    dynamic context of the calls that led to its function, both innermost first.

    The dynamic context is unknown at the start of a sample. The oldest branch
    only sets up the state and counts nothing, so consecutive samples that
    overlap by one branch count each branch once. [code_byte] reads the
    executable's code at link-time addresses.

    With [trace], prints the decisions taken. Code is named by the entry counter
    of its function (or "?"), without addresses. A run of branches in
    unannotated code prints as one line. *)
val process_sample :
  ?trace:Format.formatter ->
  t ->
  code_byte:(int64 -> int option) ->
  branches:Perf_script.Branch.t list ->
  f:(Fdo_counter.Hashed.t -> unit) ->
  unit

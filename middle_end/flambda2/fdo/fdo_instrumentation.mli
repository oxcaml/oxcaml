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

(** Handles inserting FDO counters for calls and switch arms of a function. The
    functions provided are called (via [Fdo_from_lambda_env]) during the
    translation from Lambda. *)

type t

(** Create the instrumentation context for the given function. *)
val create :
  function_:Fdo_counter.Function.t -> body_hash:Fdo_counter.Body_hash.t -> t

(** The counters of the entry edge of the function, with its body hash. *)
val entry_annotation : t -> Fdo_annotation.With_body_hash.t

(** The counter of a call of the source program ([Lapply] or [Lsend]) at the
    given location. *)
val call : t -> Lambda.scoped_location -> Fdo_counter.t

(** Reserve [reserve] many indices upfront for the counters of a branching
    construct. *)
val branches : t -> reserve:int -> Fdo_annotation.t array

(******************************************************************************
 *                                  OxCaml                                    *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

module CU_data : sig
  type t

  type raw

  val empty : unit -> t

  val write : t -> sections:File_sections.Builder.t -> raw

  val read : raw -> sections:File_sections.t -> t

  val print : Format_doc.formatter -> t -> unit
end

(** Expand tlambda into lambda by evaluating its static content. The returned
    static data contains the unit's value and templates.

    [cu_static_data] supplies other units' static data, or [None] if
    unavailable. Calls are memoized during evaluation. Unavailable data raises
    [Error] at the static reference or template instantiation being evaluated.
*)
val eval :
  cu_static_data:(Compilation_unit.t -> CU_data.t option) ->
  Lambda.lambda ->
  CU_data.t * Lambda.lambda

type box_primitive_simd_layout =
  | Vector of Lambda.unboxed_vector
  | Mask

type error =
  | Block_index_gap_overflow_possible
  | No_static_data of Compilation_unit.t
  | Box_primitive_on_simd of
      { is_unboxing : bool;
        simd : box_primitive_simd_layout
      }

exception Error of Location.t * error

(** Raise [Error] if [%box] or [%unbox] cannot be used at [layout]. *)
val check_box_layout :
  loc:Location.t -> is_unboxing:bool -> Lambda.layout -> unit

val report_error : error Format_doc.format_printer

val report_error_doc : error Format_doc.printer

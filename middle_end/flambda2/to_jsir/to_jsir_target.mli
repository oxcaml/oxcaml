(******************************************************************************
 *                                  OxCaml                                    *
 *                           Leo Lee, Jane Street                             *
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

open! Jsoo_imports.Import

val machine_width : unit -> Target_system.Machine_width.t

(** Set the widths of [Targetint] and [Targetnativeint] for the target. *)
val set_num_bits : unit -> unit

(** A name passed to a runtime primitive. JSOO/WASMOO expects a [NativeString]
    for JavaScript and a [String] for WebAssembly. *)
val name_constant : string -> Jsir.constant

(** [with_void_placeholders arity l ~placeholder] takes one element per unarized
    component of [arity], and adds a placeholder for each parameter of [arity]
    that has no component. *)
val with_void_placeholders :
  [`Complex] Flambda_arity.t -> 'a list -> placeholder:(unit -> 'a) -> 'a list

(** The number of JSIR parameters (excluding the closure) of a function whose
    parameters have the given arity, counting the void placeholders. *)
val num_params_with_void_placeholders : [`Complex] Flambda_arity.t -> int

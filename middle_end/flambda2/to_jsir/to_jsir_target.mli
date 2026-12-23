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

(** The JSIR kind of a Flambda kind, which determines the representation of a
    variable in WebAssembly ([None] for the kinds that are not supported or have
    no runtime representation). *)
val jsir_kind : Flambda_kind.t -> Jsir.Kind.t option

val jsir_kind_with_subkind : Flambda_kind.With_subkind.t -> Jsir.Kind.t option

val set_kind : Jsir.Var.t -> Flambda_kind.t -> unit

val set_kind_with_subkind : Jsir.Var.t -> Flambda_kind.With_subkind.t -> unit

val set_kind_if_unset : Jsir.Var.t -> Jsir.Kind.t -> unit

(** The kind of the JSIR variable bound to the result of a call returning this
    arity. Several unarised results are returned as a block. *)
val result_kind : _ Flambda_arity.t -> Jsir.Kind.t

(** The kinds of the unarised results of a call returning this arity. *)
val result_kinds : _ Flambda_arity.t -> Jsir.Kind.t list

(** The mixed block's WebAssembly shape, or [None] for JavaScript. [unsupported]
    reports a fatal error on a SIMD field with the enclosing primitive or static
    constant. *)
val mixed_block_shape :
  Flambda_kind.Mixed_block_shape.t ->
  unsupported:(unit -> Jsir.Kind.t) ->
  Jsir.mixed_block_shape option

(** For WebAssembly, the kind of the elements of an array of unboxed numbers,
    which are stored unboxed there. [None] for JavaScript and for the other
    arrays, which are ordinary blocks (or float arrays). *)
val unboxed_array_kind : Flambda_primitive.Array_kind.t -> Jsir.Kind.t option

(** How a block which is an array of unboxed numbers of this kind is allocated.
*)
val unboxed_array : Jsir.Kind.t -> Jsir.block_type

(** The Wasm runtime's field kind code for block index accesses. *)
val block_index_kind : Flambda_kind.With_subkind.t -> int

(** The kind of the placeholder (unit) of a parameter whose components are all
    void. *)
val void_placeholder_kind : Jsir.Kind.t

(** The kinds of the parameters (without the closure, with the void
    placeholders) and of the result of [Jsir.Code] and [Jsir.External_code]. *)
val code_kinds : Code_metadata.t -> Jsir.Kind.t list * Jsir.Kind.t

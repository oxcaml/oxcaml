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

(** The names of the compilation units and symbols that Lean code is compiled
    to. Units compiled from different Lean modules refer to each other's symbols
    by these names. *)

(** The name of the OxCaml compilation unit for a Lean module. *)
val unit_name_of_module : string -> string

(** The compilation unit of the given name, with no pack prefix. *)
val unit_of_name : string -> Compilation_unit.t

(** An injective encoding of the names of Lean declarations as identifiers. *)
val mangle : string -> string

(** The symbol, in the given unit, of the closure of the function declared with
    the given name. *)
val closure_symbol : Compilation_unit.t -> string -> Symbol.t

(** The symbol of the block that holds the constant declared with the given
    name. *)
val constant_symbol : Compilation_unit.t -> string -> Symbol.t

(** The symbol of the closure that stands for erased values in a unit. *)
val erased_symbol : Compilation_unit.t -> Symbol.t

(** The symbol of the block that holds the array of the closed terms of a unit
    that are computed when first used. *)
val cells_symbol : Compilation_unit.t -> Symbol.t

(** The symbol of the block that stands, in that array, for a closed term that
    has not been computed. *)
val unset_symbol : Compilation_unit.t -> Symbol.t

(** The symbol of the string literal of a unit with the given number. *)
val string_symbol : Compilation_unit.t -> int -> Symbol.t

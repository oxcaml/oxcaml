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

(** The compilation unit of the given name, which [importer] imports. A unit
    that is not in a pack can only import units that are not in packs. A unit of
    a pack can also import the other units of that pack, so the pack of the
    imported unit is then read from its interface, as for an OxCaml unit. Raises
    {!Lcnf.Error} if that interface cannot be found. *)
val imported_unit : importer:Compilation_unit.t -> string -> Compilation_unit.t

(** An injective encoding of the names of Lean declarations as identifiers. *)
val mangle : string -> string

(** The symbol, in the given unit, of the closure of the function declared with
    the given name. *)
val closure_symbol : Compilation_unit.t -> string -> Symbol.t

(** The symbol of the block that contains the constant declared with the given
    name. *)
val constant_symbol : Compilation_unit.t -> string -> Symbol.t

(** The symbol of the closure that represents erased values in a unit. *)
val erased_symbol : Compilation_unit.t -> Symbol.t

(** The symbol of the block that contains a unit's array of the closed terms
    that are computed when first used. *)
val cells_symbol : Compilation_unit.t -> Symbol.t

(** The symbol of the block that marks, in that array, a closed term that has
    not yet been computed. *)
val unset_symbol : Compilation_unit.t -> Symbol.t

(** The symbol of the string literal with the given number in a unit. *)
val string_symbol : Compilation_unit.t -> int -> Symbol.t

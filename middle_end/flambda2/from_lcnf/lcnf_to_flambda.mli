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

(** Translation of Lean's LCNF (see {!Lcnf}) directly into Flambda 2.

    Lean values are represented as OxCaml values: constructors without fields
    are immediates, other constructors are blocks, both numbered as OxCaml
    numbers the constructors of a variant. Unboxed scalar fields are stored
    after the pointer fields, in a mixed block.

    Code that cannot be translated is an error, reported with the errors of
    {!Lcnf}. With [-lean-stub-missing-externs] it is instead compiled to code
    that fails when it is reached. *)

type result =
  { unit : Flambda_unit.t;
    code_slot_offsets : Slot_offsets.t Code_id.Map.t;
    module_block_size : int;
        (** The module block starts with one field per root declaration, in the
            order of the input file. *)
    exported_symbols : Symbol.t list;
        (** The symbols that units compiled from other Lean modules may refer
            to. *)
    required_globals : Compilation_unit.t list
        (** The other units that this one refers to. *)
  }

val convert :
  machine_width:Target_system.Machine_width.t ->
  compilation_unit:Compilation_unit.t ->
  Lcnf.t ->
  result

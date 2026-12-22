(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** Translation of Lean's LCNF (see {!Lcnf}) directly into Flambda 2. Lean
    values are represented as stated in {!Lcnf_ctor}.

    Code that cannot be translated is an error, reported in the same way as the
    errors of {!Lcnf}. With [-lean-stub-missing-externs], such code is instead
    compiled to code that fails if it is reached. *)

(** The translation of a unit. *)
type result

(** Translates the declarations of an LCNF file, as returned by
    {!Lcnf.read_file}, into a Flambda 2 unit. The driver provides the two
    functions that consult the typing environment. [runtime_field] returns the
    position of a value of the runtime (see {!Lcnf_runtime.lookup}).
    [imported_unit] returns the compilation unit of the given name, which the
    unit imports. [stub_missing_externs] is the value of
    [-lean-stub-missing-externs]. [library_unit] is whether the unit is a unit
    of Lean's libraries, as opposed to a module of the user. *)
val convert :
  machine_width:Target_system.Machine_width.t ->
  compilation_unit:Compilation_unit.t ->
  runtime_field:(string -> int option) ->
  imported_unit:(string -> Compilation_unit.t) ->
  stub_missing_externs:bool ->
  library_unit:bool ->
  Lcnf.t ->
  result

(** The Flambda 2 unit. *)
val unit : result -> Flambda_unit.t

(** The offsets of the slots that each function's code allocates. *)
val code_slot_offsets : result -> Slot_offsets.t Code_id.Map.t

(** The format of the module block, whose size is
    {!Lcnf_unit.module_block_size}. *)
val main_module_block_format : result -> Lambda.main_module_block_format

(** See {!Lcnf_unit.exported_symbols}. *)
val exported_symbols : result -> Symbol.t list

(** The other units that this one refers to, with which it must be linked. *)
val required_globals : result -> Compilation_unit.Set.t

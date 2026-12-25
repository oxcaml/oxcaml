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

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** The lookups in the typing environment that the translation of an LCNF file
    to Flambda 2 needs. The translator is part of the middle end, which does not
    consult the typing environment, so it receives these functions from the
    driver.

    [source_file] is the LCNF file being compiled, at which errors are reported.
*)

(** The errors of the lookups. *)
type error =
  | Runtime_not_found
      (** [Lean_runtime] is not on the visible part of the load path. *)
  | Interface_of_import_not_found of string
      (** The interface of the imported unit of this name is not found. *)
  | Import_is_not_a_unit of string
      (** The imported unit of this name is a module that is not a compilation
          unit. *)

exception Error of Location.t * error
(** Raised by {!runtime_field} and {!imported_unit}, with the location of the
    LCNF file being compiled. The driver reports it as an error at that
    location. *)

val runtime_field : source_file:string -> string -> int option
(** [runtime_field ~source_file] is the function that returns the position, in
    the module block of [Lean_runtime], of the value of the given name. That
    function returns [None] if [Lean_runtime] has no such value, or if the value
    is a primitive. The application to [source_file] raises {!Error} if
    [Lean_runtime] is not on the visible part of the load path. *)

val imported_unit :
  source_file:string ->
  importer:Compilation_unit.t ->
  string ->
  Compilation_unit.t
(** The compilation unit of the given name, which [importer] imports. A unit
    that is not in a pack can only import units that are not in packs. A unit of
    a pack can also import the other units of that pack, so the pack of the
    imported unit is then read from its interface, as for an OxCaml unit. The
    interface is looked up in the directories of [-I] and of [-H]. Raises
    {!Error} if that interface cannot be found. *)

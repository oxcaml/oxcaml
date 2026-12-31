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

(** The OxCaml interface of the unit of a Lean module, written from the
    description of the interface (see {!Lcnf_interface}).

    The exporter decides which types and values the interface has and what each
    Lean type becomes. This module chooses the OxCaml names and writes the
    declarations.

    An identifier is derived from a Lean name by converting it to snake case.
    Among the names of one kind in a unit (the types, the values, the fields of
    a record, the constructors of a variant), the names that would have the same
    identifier have that identifier followed by [_Lean_] and their Lean name.
    The exception is a type, a value or a field whose Lean name is spelt as the
    identifier, which keeps it: of [aB] and [a_b], the second is [a_b]. A
    constructor never keeps it. An identifier that is a keyword
    ({!Lexer.is_keyword}) is followed by an underscore. So is the identifier of
    a type that is the name of a type of the initial environment
    ({!Predef.build_initial_env}), or of a built-in type that an interface names
    without a module. If the result is again such an identifier, as [addr_] is
    for the type [addr], another underscore follows.

    The name of a type therefore depends on all the types of its unit. The name
    of a type of another unit is computed from the description of that unit, as
    the interface of that unit names it. *)

(** The errors of the descriptions from which an interface is written. Unless
    the comment of the constructor says otherwise, [module_name] is the Lean
    module whose interface is written, [type_name] is a Lean type that the
    interface names, and [unit] is the unit of that type. *)
type error =
  | Description_not_found of {
      module_name : string;
      unit : string;
      type_name : string;
    }  (** No [.lean-deps] file is found for [unit]. *)
  | Type_not_described of {
      module_name : string;
      unit : string;
      type_name : string;
    }  (** The description of [unit] has no type [type_name]. *)
  | Other_unit of { file : string; module_name : string; unit : string }
      (** [file] describes the Lean module [module_name], whose unit is not
          [unit], the unit whose interface is written. *)
  | Other_module of { file : string; found : string; expected : string }
      (** [file], the file found for the unit of the Lean module [expected],
          describes the Lean module [found]. The interface names a type of
          [expected]. *)

exception Error of error
(** Raised by {!render}. *)

val report_error : Format.formatter -> error -> unit
(** Prints the message of an error, for the user of the compiler. The driver
    prints the same message when {!Error} is raised. *)

val render : find:(string -> string option) -> unit:string -> string -> string
(** [render ~find ~unit file] is the text of the interface of [unit], whose
    description is in the [.lean-deps] file [file]. [find other] is the
    [.lean-deps] file of the unit [other], if there is one. It is called once
    for each other unit whose types the interface names.

    Raises {!Error} if [file] describes a module whose unit is not [unit], if
    the interface names a type that the description of its unit does not have,
    or if the file found for a unit describes another module than the one whose
    type is named. That error has both Lean names, since two modules whose names
    differ only in the case of the first letter have one unit. Raises
    {!Lcnf_interface.Error} if a file has no description, more than one, or one
    that the exporter of this compiler did not write. *)

(******************************************************************************
 *                                  OxCaml                                    *
 *                          Simon Spies, Jane Street                          *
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

(** One enclosing applicative functor. A test should bind it with the module
    binding [module I = F (X1) ... (Xn)], where [F] is [scope_functor] and [I]
    is [scope_instance]. The arguments [X1] to [Xn] are chosen by the test.
    Their names and module types are given by [scope_params]. The names of the
    parameters and [I] may be used in the [law] to refer to values/types/modules
    in the arguments of the functor or the result of the functor. *)
type scope =
  { scope_functor : Longident.t;
    scope_params : (string * Parsetree.module_type) list;
    scope_instance : string
  }

(** The data for a law [law_? l (x : t) : P implies_ Q]. It consists of
    - [law_name]: the name [l] of the law (no uniqueness guarantee)
    - [law_modules]: the module path to [l] from the outside without the
      compilation unit (outermost first) (e.g., if the law is inside of
      [module M = struct ... end]), which can be used for generating more
      informative names. It cannot be relied upon as the exact path for the law,
      since it does not include, for example, anonymous module bindings
      [module _ = struct ... end].
    - [law_loc]: the location of the law in the source
    - [law_scopes]: the enclosing functor scopes (outermost first) of the law
      (see [scope])
    - [law_type_variables]: the type variables of the parameters (deduplicated),
      without their leading ['] and with their kind if not the default kind. Can
      be used to make the type variables explicit in GADT definitions for the
      parameters.
    - [law_params]: the parameters of the law [x] with their types [t]
    - [law_assumptions]: the clauses [P] of the law
    - [law_conclusion]: the clause [Q] of the law

    All paths are rewritten to reference the correct items from the outside of
    the original source file of the law. *)
type law =
  { law_name : string;
    law_modules : string list;
    law_loc : Location.t;
    law_scopes : scope list;
    law_type_variables : (string * Parsetree.jkind_annotation option) list;
    law_params : (string * Parsetree.core_type) list;
    law_assumptions : Parsetree.expression list;
    law_conclusion : Parsetree.expression
  }

type t

(** No laws data. *)
val none : t

val of_laws : law list -> t

val print : Format.formatter -> t -> unit

(** For storing in object files. *)
module Serializable : sig
  type t

  val contents : t -> string

  (** Summary of the laws data, as printed by [ocamlobjinfo]. *)
  val print_objinfo : Format.formatter -> t -> unit
end

(** [None] for [none]. *)
val serialize : t -> Serializable.t option

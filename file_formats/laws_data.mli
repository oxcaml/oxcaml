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

(** The laws of a compilation unit, as recorded in its [.cmx]/[.cmo] file.

    Each law is stored as syntax that can be used outside the unit: opens
    and local aliases are gone, and every path is rooted at a global module
    through an alias in [aliases] (the unit itself is a global module with
    its full name, e.g. [Catalog__Acl]). A file that uses the syntax binds
    the aliases first.

    A law in an applicative functor is stored in a [scope] for the functor.
    In types, the parameters of the functor are referred to by the names in
    [scope_params], as if they were bound as modules (e.g. as the fields of a
    module type), and the result of the functor is its application to them,
    e.g. [F(X).t]. In clauses, which are values, the parameters are the
    fields of the module [scope_choices], e.g. [M.X.f], and the result of the
    functor is the module [scope_instance], e.g. [I.f]. *)

type clause =
  { clause_expr : Parsetree.expression;
    clause_loc : Location.t  (** Where the clause is written. *)
  }

type law =
  { law_name : string;
    law_modules : string list;
        (** The modules between the enclosing scope (or the unit) and the
            law, outermost first. *)
    law_loc : Location.t;
    law_type_variables : (string * Parsetree.jkind_annotation option) list;
        (** The type variables of the parameters, with their kinds when they
            are not the default. *)
    law_params : (string * Parsetree.core_type) list;
    law_assumptions : clause list;
    law_conclusion : clause
  }

type scope =
  { scope_modules : string list;
        (** The modules between the enclosing scope (or the unit) and the
            functor, outermost first, ending with the functor. *)
    scope_loc : Location.t;
    scope_functor : Longident.t;
        (** The functor, as a module expression in the enclosing scope. *)
    scope_params : (string * Parsetree.module_type) list;
    scope_choices : string;
    scope_instance : string;
    scope_items : item list
  }

and item =
  | Law of law
  | Scope of scope

type laws =
  { unit_name : string;
    aliases : (string * string) list;
        (** [(alias, global)]: the laws refer to [global] as [alias], which
            is to be bound as [module alias = global]. The aliases are
            distinct from the names of the globals and of the parameters of
            scopes. *)
    items : item list
  }

type t

(** No laws data, for a unit compiled without [-allow-laws]. *)
val none : t

val of_laws : laws -> t

(** For storing in object files. *)
module Serializable : sig
  type t

  val laws : t -> laws
end

(** [None] for [none]. *)
val serialize : t -> Serializable.t option

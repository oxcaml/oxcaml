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

type clause =
  { clause_expr : Parsetree.expression;
    clause_loc : Location.t
  }

type law =
  { law_name : string;
    law_modules : string list;
    law_loc : Location.t;
    law_type_variables : (string * Parsetree.jkind_annotation option) list;
    law_params : (string * Parsetree.core_type) list;
    law_assumptions : clause list;
    law_conclusion : clause
  }

type scope =
  { scope_modules : string list;
    scope_loc : Location.t;
    scope_functor : Longident.t;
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
    items : item list
  }

type t = laws option

let none = None

let of_laws laws = Some laws

module Serializable = struct
  type t = laws

  let laws laws = laws
end

let serialize laws = laws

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

type scope =
  { scope_functor : Longident.t;
    scope_params : (string * Parsetree.module_type) list;
    scope_instance : string
  }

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

type t = law list option

let none = None

let of_laws laws = Some laws

let print_scope ppf scope =
  let param ppf (name, mty) =
    Format.fprintf ppf "@ (%s : %a)" name Pprintast.module_type mty
  in
  Format.fprintf ppf "@,@[<hov 2>scope:@ functor %a%a@ as %s@]"
    Pprintast.longident scope.scope_functor
    (Format.pp_print_list ~pp_sep:(fun _ () -> ()) param)
    scope.scope_params scope.scope_instance

let print_type_variable ppf (name, jkind) =
  match jkind with
  | None -> Format.fprintf ppf "@ '%s" name
  | Some jkind ->
    Format.fprintf ppf "@ ('%s : %a)" name Pprintast.jkind_annotation jkind

let print_param ppf (name, ty) =
  Format.fprintf ppf "@ (%s : %a)" name Pprintast.core_type ty

let print_law ppf law =
  let none _ () = () in
  Format.fprintf ppf "@[<v 2>law %s:%a"
    (String.concat "." (law.law_modules @ [law.law_name]))
    (Format.pp_print_list ~pp_sep:none print_scope)
    law.law_scopes;
  if law.law_type_variables <> []
  then
    Format.fprintf ppf "@,@[<hov 2>type variables:%a@]"
      (Format.pp_print_list ~pp_sep:none print_type_variable)
      law.law_type_variables;
  if law.law_params <> []
  then
    Format.fprintf ppf "@,@[<hov 2>parameters:%a@]"
      (Format.pp_print_list ~pp_sep:none print_param)
      law.law_params;
  List.iter
    (fun assumption ->
      Format.fprintf ppf "@,@[<hov 2>assumption:@ %a@]" Pprintast.expression
        assumption)
    law.law_assumptions;
  Format.fprintf ppf "@,@[<hov 2>conclusion:@ %a@]@]" Pprintast.expression
    law.law_conclusion

let print ppf t =
  List.iter
    (fun law -> Format.fprintf ppf "@[<v>%a@]@." print_law law)
    (Option.value t ~default:[])

module Serializable = struct
  type t = string

  let contents laws = laws

  let print_objinfo ppf (_ : t) = Format.fprintf ppf "Unit with laws data"
end

let serialize t = Option.map (fun (_ : law list) -> "(* Laws *)\n") t

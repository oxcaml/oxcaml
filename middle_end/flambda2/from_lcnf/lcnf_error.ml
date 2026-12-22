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

type error =
  | Wrong_unit_name of
      { module_name : string;
        expected : string;
        actual : string
      }
  | Too_many_parameters of
      { decl : Lcnf.Name.t;
        params : int
      }
  | Runtime_lacks of string
  | Unbound_variable of Lcnf.Var.t
  | Unbound_join_point of Lcnf.Var.t
  | Wrong_number_of_jump_arguments of
      { join_point : Lcnf.Var.t;
        args : int;
        params : int
      }
  | Sproj_with_wrong_base of
      { ctor : Lcnf.ctor;
        base : int
      }
  | Root_without_boxed_version of Lcnf.Name.t
  | Root_not_computed of Lcnf.Name.t
  | Root_without_code of Lcnf.Name.t
  | Unsupported_code of
      { module_name : string;
        reasons : string list
      }
  | In_declaration of Lcnf.Name.t * error

exception Error of Location.t * error

let error ?(loc = Location.none) error = raise (Error (loc, error))

let in_declaration (decl : Lcnf.decl) f =
  try f () with
  | Error (loc, ((In_declaration _ | Unsupported_code _) as error)) ->
    raise (Error (loc, error))
  | Error
      ( loc,
        (( Wrong_unit_name _ | Too_many_parameters _ | Runtime_lacks _
         | Unbound_variable _ | Unbound_join_point _
         | Wrong_number_of_jump_arguments _ | Sproj_with_wrong_base _
         | Root_without_boxed_version _ | Root_not_computed _
         | Root_without_code _ ) as error) ) ->
    let loc =
      if Location.is_none loc
      then Option.value decl.loc ~default:Location.none
      else loc
    in
    raise (Error (loc, In_declaration (decl.name, error)))

let in_file file f =
  try f ()
  with Error (loc, error) when Location.is_none loc ->
    raise (Error (Location.in_file file, error))

let rec report_error ppf error =
  let open Format_doc in
  let name = Lcnf.Name.display in
  let number = Lcnf.Var.to_int in
  match error with
  | Wrong_unit_name { module_name; expected; actual } ->
    fprintf ppf
      "This file holds the Lean module %s, which must be compiled as the unit \
       %s (%s.cmx), not %s"
      module_name expected expected actual
  | Too_many_parameters { decl; params } ->
    fprintf ppf
      "The Lean declaration %s has %d parameters; at most %d are supported"
      (name decl) params (Lambda.max_arity ())
  | Runtime_lacks function_name ->
    fprintf ppf
      "The Lean runtime (Lean_runtime) lacks %s, which this compiler calls: \
       the runtime does not match the compiler"
      function_name
  | Unbound_variable var ->
    fprintf ppf "Variable %d is used before it is bound" (number var)
  | Unbound_join_point join_point ->
    fprintf ppf "Jump to join point %d, which is not bound here"
      (number join_point)
  | Wrong_number_of_jump_arguments { join_point; args; params } ->
    fprintf ppf "Jump to join point %d with %d arguments; it has %d parameters"
      (number join_point) args params
  | Sproj_with_wrong_base { ctor; base } ->
    fprintf ppf "sproj of %s with base %d; expected %d"
      (name (Lcnf_ctor.name ctor))
      base
      (Lcnf_ctor.scalar_base ctor)
  | Root_without_boxed_version decl ->
    fprintf ppf
      "The root %s takes or returns unboxed values, and there is no \
       declaration %s._boxed of its boxed version"
      (name decl) (name decl)
  | Root_not_computed decl ->
    fprintf ppf "The root %s is a constant that this unit does not define"
      (name decl)
  | Root_without_code decl ->
    fprintf ppf
      "The root %s is imported or external; expected a declaration with code \
       or computed by an initialiser"
      (name decl)
  | Unsupported_code { module_name; reasons } ->
    fprintf ppf
      "Cannot compile the Lean module %s:%s\n\
       With -lean-stub-missing-externs, the module compiles, and the program \
       fails if it reaches any of this code."
      module_name
      (String.concat "" (List.map (fun reason -> "\n  " ^ reason) reasons))
  | In_declaration (decl, error) ->
    fprintf ppf "In declaration %s: %a" (name decl) report_error error

let () =
  Location.register_error_of_exn (function
    | Error (loc, error) ->
      Some (Location.error_of_printer ~loc report_error error)
    | _ -> None)

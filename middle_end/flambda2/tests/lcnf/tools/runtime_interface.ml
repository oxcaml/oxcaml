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

module String_map = Map.Make (String)

type t =
  { values : Types.type_expr String_map.t;
    (* The types of the interface that abbreviate another type and have no
       parameters. *)
    abbreviations : (Ident.t * Types.type_expr) list
  }

let read file =
  let signature, (_ : Mode.Staticity.Const.t) =
    try (Cmi_format.read_cmi file).cmi_sign
    with Cmi_format.Error _ as error ->
      Location.report_exception Format.err_formatter error;
      exit 2
  in
  List.fold_left
    (fun t (item : Types.signature_item) ->
      match[@ocaml.warning "-fragile-match"] item with
      | Sig_value (id, { val_type; val_kind = Val_reg _; _ }, _) ->
        { t with values = String_map.add (Ident.name id) val_type t.values }
      | Sig_type (id, { type_params = []; type_manifest = Some ty; _ }, _, _) ->
        { t with abbreviations = (id, ty) :: t.abbreviations }
      (* Every other item is ignored: a value that is not a regular one, a type
         that is not an abbreviation without parameters, and an item of any
         other kind. Only values and such types are read here, so the case is a
         wildcard and the warning for fragile matches is disabled: a new
         constructor of [Types.signature_item] then needs no case. *)
      | _ -> t)
    { values = String_map.empty; abbreviations = [] }
    signature

let defines t name = String_map.mem name t.values

(* The part of a type that determines how its values are passed. Annotations of
   polymorphism and of modes are looked through. *)
type shape =
  | Function of Types.type_expr * Types.type_expr
  (* A type constructor without arguments. *)
  | Constructor of Path.t
  | Other

let rec shape ty =
  match Types.get_desc ty with
  | Tarrow (_, parameter, result, _) -> Function (parameter, result)
  | Tconstr (path, [], _) -> Constructor path
  | Tpoly (ty, _) | Tmod (ty, _) | Trepr (ty, _) -> shape ty
  | Tconstr (_, _ :: _, _)
  | Tvar _ | Ttuple _ | Tunboxed_tuple _ | Tobject _ | Tfield _ | Tquote _
  | Tsplice _ | Tquote_eval _ | Tnil | Tlink _ | Tsubst _ | Tvariant _
  | Tunivar _ | Tpackage _ | Tof_kind _ | Tbox _ ->
    Other

let is_function ty =
  match shape ty with Function _ -> true | Constructor _ | Other -> false

(* The functions of C's mathematical library that Lean uses. *)
let mathematical =
  [ "acos";
    "acosh";
    "asin";
    "asinh";
    "atan";
    "atan2";
    "atanh";
    "cbrt";
    "ceil";
    "cos";
    "cosh";
    "exp";
    "exp2";
    "fabs";
    "floor";
    "fma";
    "log";
    "log10";
    "log1p";
    "log2";
    "pow";
    "round";
    "sin";
    "sinh";
    "sqrt";
    "tan";
    "tanh" ]

(* Whether Lean code can name a function of the runtime with this name. The
   functions of C's mathematical library have a variant for [Float32], whose
   name ends with [f]. *)
let is_name_for_lean name =
  String.starts_with ~prefix:"lean_" name
  || List.exists
       (fun function_ ->
         String.equal name function_ || String.equal name (function_ ^ "f"))
       mathematical

let functions_for_lean t =
  String_map.fold
    (fun name ty names ->
      if is_name_for_lean name && is_function ty then name :: names else names)
    t.values []
  |> List.rev

let value = "value"

(* The unboxed types as which the compiler passes the scalars of Lean, under
   each of their names. *)
let unboxed =
  [ "int#", "int#";
    "Lean_prim.lean_bool", "int#";
    "int64#", "int64#";
    "int64_u", "int64#";
    "nativeint#", "nativeint#";
    "nativeint_u", "nativeint#";
    "float#", "float#";
    "float_u", "float#";
    "float32#", "float32#";
    "float32_u", "float32#" ]

(* How a value of an OxCaml type is represented: one of the unboxed
   representations above, [value], or the name of the type for another unboxed
   type. An abbreviation of the interface stands for the type that it
   abbreviates. Types of other modules are not expanded. *)
let rec representation t ty =
  match shape ty with
  | Constructor path -> (
    let abbreviated =
      match path with
      | Pident id ->
        List.find_opt
          (fun (abbreviation, _) -> Ident.same abbreviation id)
          t.abbreviations
      | Pdot _ | Papply _ | Pextra_ty _ -> None
    in
    match abbreviated with
    | Some (_, ty) -> representation t ty
    | None -> (
      let name = Path.name path in
      match List.assoc_opt name unboxed with
      | Some representation -> representation
      | None ->
        if
          String.ends_with ~suffix:"#" name
          || String.ends_with ~suffix:"_u" name
        then name
        else value))
  | Function _ | Other -> value

(* The types of the parameters of a function, then the type of its result. *)
let rec parameters_and_result ty =
  match shape ty with
  | Function (parameter, result) -> parameter :: parameters_and_result result
  | Constructor _ | Other -> [ty]

let representations t name =
  Option.map
    (fun ty -> List.map (representation t) (parameters_and_result ty))
    (String_map.find_opt name t.values)

let printed_type t name =
  (* The printer breaks a long type into lines. *)
  let printed =
    Format.asprintf "%a" Printtyp.type_scheme (String_map.find name t.values)
  in
  String.concat " "
    (List.filter
       (fun word -> not (String.equal word ""))
       (String.split_on_char ' '
          (String.map (function '\n' -> ' ' | c -> c) printed)))

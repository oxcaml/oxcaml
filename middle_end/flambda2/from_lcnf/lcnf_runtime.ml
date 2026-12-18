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

module L = Lcnf
module String_set = Misc.Stdlib.String.Set

let module_name = "Lean_runtime"

let unit =
  Compilation_unit.create Compilation_unit.Prefix.empty
    (Compilation_unit.Name.of_string module_name)

(* Created afresh at each call, since Flambda's symbol tables may be emptied
   between units. *)
let symbol () =
  Flambda2_import.Symbol.for_compilation_unit unit |> Symbol.create_wrapped

(** The functions of the C mathematical library that Lean's [Float] and
    [Float32] operations are declared with. *)
let c_math_functions =
  let double =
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
  in
  String_set.of_list (double @ List.map (fun name -> name ^ "f") double)

(** Whether the runtime may implement the C function of this name. The other
    values of [Lean_runtime] are not to be called by Lean code. *)
let is_runtime_name name =
  String.starts_with ~prefix:"lean_" name
  || String_set.mem name c_math_functions

let lid name : Longident.t =
  Ldot (Location.mknoloc (Longident.Lident module_name), Location.mknoloc name)

let check_is_available () =
  match
    Env.find_module_by_name_lazy (Lident module_name) (Lazy.force Env.initial)
  with
  | exception Not_found ->
    L.error
      "Cannot find the Lean runtime (lean_runtime.cmi): add -I +lean_runtime, \
       or reinstall the runtime of this compiler"
  | (_ : Path.t * Subst.Lazy.module_declaration) -> ()

let find name =
  let env = Lazy.force Env.initial in
  match Env.find_value_by_name (lid name) env with
  | exception Not_found -> None
  | ( _,
      { val_kind = Val_prim _ | Val_mut _ | Val_ivar _ | Val_self _ | Val_anc _;
        _
      } ) ->
    None
  | path, { val_kind = Val_reg _; _ } -> (
    match Env.find_value_address ~loc:Location.none path env with
    | Adot (Aunit _, _, field) -> Some field
    | Adot ((Alocal _ | Adot _), _, _) | Aunit _ | Alocal _ -> None)

let field name = if is_runtime_name name then find name else None

let required_field name =
  match find name with
  | Some field -> field
  | None ->
    L.error
      "The Lean runtime (%s) lacks %s, which this compiler calls: the runtime \
       does not match the compiler"
      module_name name

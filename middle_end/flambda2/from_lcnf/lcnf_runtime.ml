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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

module String_set = Misc.Stdlib.String.Set

let module_name = "Lean_runtime"

let unit =
  Compilation_unit.create Compilation_unit.Prefix.empty
    (Compilation_unit.Name.of_string module_name)

(* Created afresh at each call, since Flambda's symbol tables may be emptied
   between units. *)
let symbol () =
  Flambda2_import.Symbol.for_compilation_unit unit |> Symbol.create_wrapped

(* The functions of the C mathematical library that Lean's [Float] and [Float32]
   operations are declared with. *)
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

(* The other values of [Lean_runtime] are not to be called by Lean code. *)
let is_runtime_name name =
  String.starts_with ~prefix:"lean_" name
  || String_set.mem name c_math_functions

(* The functions of the runtime that a closed term may apply and still be
   recomputed at each use. These functions have no effects, cannot fail and are
   small enough to be inlined, so that when applied to literals they simplify to
   a constant. *)
let recomputable_externs =
  let widths = ["8"; "16"; "32"; "64"] in
  let sized prefix names =
    List.concat_map
      (fun width -> List.map (fun name -> prefix ^ width ^ "_" ^ name) names)
      widths
  in
  String_set.of_list
    (sized "lean_uint" ["of_nat"; "neg"]
    @ sized "lean_int" ["of_nat"; "of_int"; "neg"]
    @ [ "lean_usize_of_nat";
        "lean_usize_neg";
        "lean_isize_of_nat";
        "lean_isize_of_int";
        "lean_isize_neg";
        "lean_nat_to_int";
        "lean_int_neg";
        "lean_uint64_to_float";
        "lean_float_add";
        "lean_float_sub";
        "lean_float_mul";
        "lean_float_div";
        "lean_float_negate" ])

let is_recomputable name = String_set.mem name recomputable_externs

type lookup = string -> int option

let field (lookup : lookup) name =
  if is_runtime_name name then lookup name else None

let required_field (lookup : lookup) name =
  match lookup name with
  | Some field -> field
  | None -> Lcnf_error.error (Runtime_lacks name)

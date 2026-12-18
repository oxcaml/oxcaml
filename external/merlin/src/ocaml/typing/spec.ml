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

type constant = Const_int of int

type arg_label =
  | Nolabel
  | Labelled of string

type expression =
  | Sexp_var of Ident.t
  | Sexp_global of Path.t
  | Sexp_primitive of Path.t
  | Sexp_constant of constant
  | Sexp_apply of expression * (arg_label * expression) list

(* Traversals *)

let rec map_paths ~value_path e =
  match e with
  | Sexp_var _ | Sexp_constant _ -> e
  | Sexp_global path -> Sexp_global (value_path path)
  | Sexp_primitive path -> Sexp_primitive (value_path path)
  | Sexp_apply (funct, args) ->
    Sexp_apply
      ( map_paths ~value_path funct,
        List.map (fun (lbl, e) -> lbl, map_paths ~value_path e) args )

let rec rename_vars ~rename e =
  match e with
  | Sexp_var id -> Sexp_var (rename id)
  | Sexp_global _ | Sexp_primitive _ | Sexp_constant _ -> e
  | Sexp_apply (funct, args) ->
    Sexp_apply
      ( rename_vars ~rename funct,
        List.map (fun (lbl, e) -> lbl, rename_vars ~rename e) args )

type namespace = Value

let rec paths_rev acc = function
  | Sexp_var _ | Sexp_constant _ -> acc
  | Sexp_global path | Sexp_primitive path -> (Value, path) :: acc
  | Sexp_apply (funct, args) ->
    List.fold_left
      (fun acc (_, e) -> paths_rev acc e)
      (paths_rev acc funct) args

let paths e = List.rev (paths_rev [] e)

(* Equality. [vars] relates the free variables of the first expression to those
   of the second. *)

let lookup vars id =
  Option.map snd (List.find_opt (fun (id', _) -> Ident.same id id') vars)

let same_var vars id1 id2 =
  match lookup vars id1 with
  | Some id2' -> Ident.same id2 id2'
  | None ->
    Misc.fatal_errorf "Spec.alpha_equal: unbound variable %a" Ident.print id1

let same_constant c1 c2 =
  match c1, c2 with Const_int n1, Const_int n2 -> Int.equal n1 n2

let same_arg_label l1 l2 =
  match l1, l2 with
  | Nolabel, Nolabel -> true
  | Labelled s1, Labelled s2 -> String.equal s1 s2
  | (Nolabel | Labelled _), _ -> false

let rec alpha_equal ~same_path ~vars e1 e2 =
  match e1, e2 with
  | Sexp_var id1, Sexp_var id2 -> same_var vars id1 id2
  | Sexp_global p1, Sexp_global p2 -> same_path Value p1 p2
  | Sexp_primitive p1, Sexp_primitive p2 -> same_path Value p1 p2
  | Sexp_constant c1, Sexp_constant c2 -> same_constant c1 c2
  | Sexp_apply (funct1, args1), Sexp_apply (funct2, args2) ->
    alpha_equal ~same_path ~vars funct1 funct2
    && List.equal
         (fun (l1, e1) (l2, e2) ->
           same_arg_label l1 l2 && alpha_equal ~same_path ~vars e1 e2)
         args1 args2
  | ( ( Sexp_var _ | Sexp_global _ | Sexp_primitive _ | Sexp_constant _
      | Sexp_apply _ ),
      _ ) ->
    false

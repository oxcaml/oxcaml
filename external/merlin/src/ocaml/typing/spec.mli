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

(** Specification expressions. Local variables are [Ident.t] and globals are
    [Path.t]. *)

type constant = Const_int of int

type arg_label =
  | Nolabel
  | Labelled of string

(** Globals are [Path.t] rather than [Path.unapplied], because substitution can
    introduce functor applications (e.g., [module M := F(A)] turns [M.x] into
    [F(A).x]). *)
type expression =
  | Sexp_var of Ident.t
  | Sexp_global of Path.t
  | Sexp_primitive of Path.t
  | Sexp_constant of constant
  | Sexp_apply of expression * (arg_label * expression) list
      (** The arguments are in the order of the function type's parameters
          (e.g., for [f : x:int -> y:int -> int], [f ~y:2 ~x:1] has already been
          rewritten to [f ~x:1 ~y:2]). Partial applications are allowed, but
          only if they form a prefix of the type's parameters, so no argument
          can be [Omitted] in the sense of the typedtree (e.g., [f ~x:1] is
          allowed, but [f ~y:2] is disallowed). *)

(** {1 Traversals} *)

val map_paths : value_path:(Path.t -> Path.t) -> expression -> expression

(** Rename local variables, leaving global paths unchanged. [rename] must be
    consistent across occurrences of the same identifier. *)
val rename_vars : rename:(Ident.t -> Ident.t) -> expression -> expression

(** The namespaces of the global paths of an expression: values. *)
type namespace = Value

(** The global paths of an expression with their namespaces, in traversal order.
*)
val paths : expression -> (namespace * Path.t) list

(** Equality up to the renaming of local variables. [same_path] compares global
    paths. [vars] relates the free variables of the first expression to those of
    the second. *)
val alpha_equal :
  same_path:(namespace -> Path.t -> Path.t -> bool) ->
  vars:(Ident.t * Ident.t) list ->
  expression ->
  expression ->
  bool

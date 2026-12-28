(******************************************************************************
 *                                  OxCaml                                    *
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

(** The parser.

    This is a hand-written recursive-descent parser. It accepts the language
    described by the Menhir grammar in [parser.mly], and builds the same
    parsetrees.

    {b Warning:} this module is unstable and part of
    {{!Compiler_libs}compiler-libs}.

*)

include module type of struct
  include Parser_token
end

(** {1 Strict entry points}

    These read tokens by calling the given function, which must also set the
    positions of the lexing buffer, as [Lexer.token] does. They raise
    [Syntaxerr.Error] at the first syntax error, and let the exceptions of the
    token function through. [toplevel_phrase] raises [End_of_file] at the end
    of the input, and never reads the token that follows the [;;] that ends a
    phrase. *)

val implementation :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.structure
val interface :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.signature
val toplevel_phrase :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.toplevel_phrase
val use_file :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.toplevel_phrase list
val parse_module_type :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.module_type
val parse_module_expr :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.module_expr
val parse_core_type :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.core_type
val parse_expression :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.expression
val parse_pattern :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.pattern
val parse_constr_longident :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t
val parse_val_longident :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t
val parse_mty_longident :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t
val parse_mod_ext_longident :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t
val parse_mod_longident :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t
val parse_any_longident :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t
val parse_unprefixed_compilation_unit :
  (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Compilation_unit.t

(** {1 Recovering entry points}

    These never fail because of a syntax error. They return a parsetree for the
    whole input, in which what is missing is represented by holes, and the
    errors that were found, in source order. The parsetree is the one that the
    strict entry points return if and only if there are no errors.

    An exception raised by the token function is treated as an error too: it is
    added to the list and parsing resumes with the next token. Like the strict
    one, [toplevel_phrase] raises [End_of_file] at the end of the input (once
    the errors of the last phrase have been returned).

    Every node that recovery invents has a ghost location, which is empty and
    just before the token where the error was found when nothing was
    consumed. Such holes are [Pexp_hole] for expressions, [Pmod_hole] for
    module expressions, [Ppat_any] for patterns, [Ptyp_any] for types, an
    empty signature for module types, an empty [object end] for class
    expressions and class types, [Pjk_default] for kinds, [0] for constants,
    ["_"] for names, [Lident "_"] for long identifiers, and [Pstr_eval] or
    [Psig_extension] of such holes for definitions. *)
module Recovering : sig
  val implementation :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.structure * exn list
  val interface :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.signature * exn list
  val toplevel_phrase :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf ->
    Parsetree.toplevel_phrase * exn list
  val use_file :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf ->
    Parsetree.toplevel_phrase list * exn list
  val parse_module_type :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf ->
    Parsetree.module_type * exn list
  val parse_module_expr :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf ->
    Parsetree.module_expr * exn list
  val parse_core_type :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.core_type * exn list
  val parse_expression :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.expression * exn list
  val parse_pattern :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Parsetree.pattern * exn list
  val parse_constr_longident :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t * exn list
  val parse_val_longident :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t * exn list
  val parse_mty_longident :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t * exn list
  val parse_mod_ext_longident :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t * exn list
  val parse_mod_longident :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t * exn list
  val parse_any_longident :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Longident.t * exn list
  val parse_unprefixed_compilation_unit :
    (Lexing.lexbuf -> token) -> Lexing.lexbuf -> Compilation_unit.t * exn list
end

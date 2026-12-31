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

(** The rules that are applied to the lines of the output of a program before
    the output is compared: those of [lean_test run -normalise] and of
    [lean_test lean-repository check -rules]. *)

(** A rule, for the lines of the output of one program. It replaces each match
    of a regular expression in a line, or removes the lines that a regular
    expression matches. *)
type t

(** [replace regexp text] replaces each match of [regexp] in a line with [text],
    as [Str.global_replace] does. *)
val replace : Str.regexp -> string -> t

(** [read file name] returns the rules of [file] for the test or the program
    [name]. Each line of the file that is neither empty nor a comment is

    {v NAME replace "REGEXP" "TEXT" v}

    or

    {v NAME drop "REGEXP" v}

    where the regular expression is in the syntax of [Str] and the strings are
    written as in OCaml. Reports a line that it cannot read and exits with the
    status 2. *)
val read : string -> string -> t list

(** Whether a regular expression matches a part of a line. *)
val matches : Str.regexp -> string -> bool

(** [apply rules line] returns [line] with the replacements of [rules] made in
    order, or [None] if a rule of [rules] removes the line. *)
val apply : t list -> string -> string option

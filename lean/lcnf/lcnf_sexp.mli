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

(** The s-expressions of the files written by the exporter of LCNF code. An atom
    is a sequence of characters other than white space, parentheses and quotes.
    In a string, a quote or a backslash is preceded by a backslash, and [\xHH]
    denotes the byte with hexadecimal code [HH]. *)

(** An s-expression, with the offsets of its first character and of the
    character after it. *)
type t = private
  { start : int;
    stop : int;
    form : form
  }

(** The form of an s-expression: an atom, a string or a list. *)
and form =
  | Atom of string
  | String of string
      (** The bytes that the string denotes: its text without the quotes, with
          each escape replaced by its character. *)
  | List of t list

(** The errors of the syntax of a text. *)
type error =
  | Unterminated_string  (** A string has no closing quote. *)
  | Invalid_hex_escape
      (** In a string, [\x] is not followed by two hexadecimal digits. *)
  | Unknown_escape
      (** In a string, a backslash is not followed by a quote, a backslash or
          [x]. *)
  | Unclosed_list  (** A list has no closing parenthesis. *)
  | Unmatched_parenthesis  (** A closing parenthesis closes no list. *)

(** An error in the text between the two offsets. *)
exception Error of int * int * error

(** The top-level s-expressions of a text. Raises {!Error} if the text is not a
    sequence of s-expressions. The stack used does not grow with the nesting
    depth of the input. *)
val parse : string -> t list

(** Prints the outline of an s-expression: the first elements of its lists, to a
    limited depth. *)
val print_outline : Format.formatter -> t -> unit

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

(** How the checks and reports on the functions of the runtime and on the LCNF
    files fail, and how they read their inputs. *)

(** Prints the message after ["lean_test: "] on the standard error, and exits
    with the status 2. *)
val fail : ('a, unit, string, 'b) format4 -> 'a

(** The value of an option that a command requires. Fails with the usage message
    if the option was not given. *)
val required : usage:string -> 'a option -> 'a

(** The LCNF files that the arguments name. An argument is an LCNF file, or a
    directory, which stands for the LCNF files that it contains, in the order of
    their names. *)
val lcnf_files : string list -> string list

(** The name of the OxCaml compilation unit of an LCNF file: the name of the
    file without its directory and its extension. *)
val unit_name : string -> string

(** Reads an LCNF file. Reports the error and exits with the status 2 if the
    reader rejects the file. *)
val read_unit : string -> Lcnf.t

(** The functions that a file lists, with the text that follows each. A line
    lists a function if it starts with the name of the function, which is
    followed by white space or ends the line. The other lines are comments. *)
val listed : string -> (string * string) list

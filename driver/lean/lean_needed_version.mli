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

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** The version of Lean that this compiler needs (see {!Lean_toolchain}): the
    option that prints it, and the check that the Lean in use is that version.
*)

(** The lines that [lean --version] printed are not the single line that the
    version of Lean that the compiler needs prints. A second line, or a carriage
    return at the end of the line, is an error too. [executable] is the Lean
    executable, and [found] is those lines. *)
type error = Other_version of { executable : string; found : string list }

exception Error of error
(** Raised by {!check}. *)

val report_error : Format.formatter -> error -> unit
(** Prints the message of an error, for the user of the compiler: the lines
    found, and the version and the commit that the compiler needs. The driver
    prints the same message when {!Error} is raised. *)

val option : string * Arg.spec * string
(** The option [-lean-version], which prints the name of the toolchain that the
    compiler needs and exits. *)

val check : string list -> unit
(** [check lines] fails unless [lines], which [lean --version] printed, are one
    line that describes the toolchain that the compiler needs, or a Lean built
    from the sources of that toolchain. The version numbers must be those of the
    toolchain. The description of the version must be that of the toolchain, or
    [pre], which a Lean built from source prints unless its build sets another.
    The commit, if Lean printed one, must be that of the toolchain. A Lean built
    outside a Git repository prints none, and the check then accepts a build of
    other sources with the same version numbers. *)

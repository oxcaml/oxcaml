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

(** The Lean runtime, which is written in OxCaml: the [Lean_runtime] module. A
    function of the runtime is found by the name that Lean declares it with
    ([@[extern "c_name"]]) and called as an OxCaml function. *)

(** The compilation unit [Lean_runtime]. *)
val unit : Compilation_unit.t

(** The symbol of the module block of [Lean_runtime]. *)
val symbol : unit -> Symbol.t

(** Fails with {!Lcnf.Error} if [Lean_runtime] is not on the load path. *)
val check_is_available : unit -> unit

(** The position in the module block of the function with the given C name, if
    the runtime has it. Only names starting with [lean_], and those of the
    functions of the C mathematical library that Lean uses, are looked up. *)
val field : string -> int option

(** The position of a function that the compiler itself calls and that every
    version of the runtime has. Such functions have names starting with
    [oxcaml_] when Lean's runtime has no function like them, so that Lean code
    cannot name them. *)
val required_field : string -> int

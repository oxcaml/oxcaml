(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** The Lean runtime, which is the OxCaml module [Lean_runtime]. A function of
    the runtime is looked up by the name given in its Lean declaration
    ([@[extern "c_name"]]), and is called as an OxCaml function. *)

(** The compilation unit [Lean_runtime]. *)
val unit : Compilation_unit.t

(** The symbol of the module block of [Lean_runtime]. *)
val symbol : unit -> Symbol.t

(** Whether the C function of this name belongs to Lean's runtime, as opposed to
    the program. This is the case if the name starts with [lean_], or is that of
    a function of the C mathematical library used by Lean. *)
val is_runtime_name : string -> bool

(** Whether a closed term may apply the function of the runtime with the given C
    name and still be recomputed at each use. *)
val is_recomputable : string -> bool

(** The position in the module block of [Lean_runtime] of the value with the
    given name, if there is one. The translator receives this function from the
    driver, since the middle end does not consult the typing environment. *)
type lookup = string -> int option

(** The position in the module block of the function with the given C name, if
    the runtime provides it. Only the names accepted by {!is_runtime_name} are
    looked up. *)
val field : lookup -> string -> int option

(** The position of a function that the compiler itself calls, and which every
    version of the runtime provides. If Lean's runtime has no equivalent
    function, the name starts with [oxcaml_], so that Lean code cannot refer to
    it. Raises {!Lcnf_error.Error} if the runtime lacks the function. *)
val required_field : lookup -> string -> int

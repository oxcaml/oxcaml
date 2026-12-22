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

@@ portable

(** Lean values of any type. *)

(** A Lean value, represented as described in [Lean_runtime]. *)
type t

(** The value as an [Obj.t], for code that inspects its representation. *)
external to_obj : t -> Obj.t = "%identity"

(** An [Obj.t] as a Lean value. The argument must be a Lean value, or a value
    that the runtime stores in place of one. The optimiser does not see through
    this conversion. *)
external unsafe_from_obj : Obj.t -> t = "%obj_magic"

(** A Lean value that OxCaml code passes to Lean code. The interface of a Lean
    module has this type, instead of [t], wherever OxCaml code supplies a value
    whose Lean type has no OxCaml type. Compiled Lean code relies on the Lean
    type of such a value, which nothing checks. *)
type unchecked

(** A Lean value, to be passed to Lean code. The caller must have established
    that the value has the Lean type that the receiving Lean code expects, with
    the same parameters: a [Fin 3] where it expects a [Fin 3]. Lean code that
    receives a value of another Lean type can read outside an array, crash or
    return a wrong result. *)
external unchecked : t -> unchecked = "%identity"

(** A function that OxCaml code passes to Lean code as a pure function, where
    ['f] is the type of the function. The interface of a Lean module has this
    type wherever OxCaml code supplies a function that is not an action of [IO]
    or [ST]. Compiled Lean code relies on the function being pure, which nothing
    checks. *)
type 'f unchecked_pure

(** A function, to be passed to Lean code as a pure function. The caller must
    have established that the function returns the same result whenever it is
    applied to the same arguments, and that it has no effect that the program
    observes. An action of [IO] is not such a function, and neither is a
    function that reads a mutable value that changes. Lean code can call the
    function fewer or more times than its source does. It can also use a proof
    about the result of one call for the result of another. With a function that
    is not pure, it can then read outside an array, crash or return a wrong
    result. *)
external unchecked_pure : 'f -> 'f unchecked_pure = "%identity"

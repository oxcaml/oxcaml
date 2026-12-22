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

(** The token of the state of [IO]. The interface of a Lean module has this
    type for the token in every position: the last parameter of an action of
    [IO], [BaseIO] or [EIO], the parameter of a function of the token that is
    not an action, and the result of a function that returns the token. OxCaml
    code runs an action by applying it to {!token}. A token is not a [unit],
    which in an interface is Lean's [Unit] only: a token that Lean code supplies
    is not always the value {!token}, and it can be a closure. A token is not an
    {!erased} either, since Lean code can apply an erased value. A token must
    not be compared, hashed or serialised. *)
type token

(** The token of the state of [IO], for OxCaml code to pass to an action. It is
    the value that the runtime passes when it runs an action. Compiled Lean
    code does not read the token of an action. *)
val token : token

(** A value that Lean erases at run time and that is neither a proof nor a
    token: a type or a family of types. The interface of a Lean module has this
    type for a parameter of a function that is a type or a family, such as [α]
    in [(α : Type) → α → α], and for nothing else. OxCaml code passes {!erased}
    for such a parameter. An erased value is not a [unit]. It must not be
    compared, hashed or serialised. *)
type erased

(** An erased value, for OxCaml code to pass. It is a closure that returns
    itself when it is applied, as the erased values that compiled Lean code
    creates are: Lean code can apply an erased value to any number of arguments,
    and expects the same value back. Every value of type {!erased} is such a
    closure. *)
val erased : erased

(** A function that OxCaml code passes to Lean code as a pure function, where
    ['f] is the type of the function. The interface of a Lean module has this
    type wherever OxCaml code supplies a function that is not an action of
    [IO], [BaseIO] or [EIO]. An action is a function whose own parameter is the
    token of the state of [IO], of type {!token}, and whose result is the
    result of an action for that state (Lean's [ST.Out] or [EST.Out]). A
    function that takes the token and returns anything else, such as a Lean
    [Tok → Nat] where [Tok] is the type of the token, is a pure function. Its
    parameter has the type {!token} too: where OxCaml code supplies it, it is
    a [(token -> Lean_types.Nat.t) unchecked_pure], and the action
    [BaseIO Nat] is a [token -> Lean_types.Nat.t]. A function that returns an
    action, such as a Lean [Nat → IO Unit], is not an action either: it is a
    pure function of the parameters before the token. Compiled Lean code
    relies on the function being pure, which nothing checks. *)
type 'f unchecked_pure

(** A function, to be passed to Lean code as a pure function. The caller must
    have established that the function returns the same result whenever it is
    applied to the same arguments, and that it has no effect that the program
    observes. An action of [IO] is not such a function, and neither is a
    function that reads a mutable value that changes. Lean code can call the
    function fewer or more times than its source does. It can also use a proof
    about the result of one call for the result of another. With a function that
    is not pure, it can then read outside an array, crash or return a wrong
    result.

    Where the Lean type of the function returns an action, as [Nat → IO Unit]
    does, the result of the function is that action. The caller must then have
    established that applying the function to the parameters before the token
    has no effect, and returns an action that behaves in the same way each
    time. Nothing is required of the action itself, which may have effects and
    may return a different value each time it runs. A function written as
    [fun n _ -> ...] meets the requirement, since none of it is evaluated
    before it receives the token. A function written as
    [fun n -> incr calls; fun _ -> ...] does not. The type ['f] shows the
    token of an action: the Lean type [Unit → BaseIO Nat] has the ['f]
    [unit -> token -> Lean_types.Nat.t], and [Unit → Unit → Nat], which must be
    pure as a whole, has [unit -> unit -> Lean_types.Nat.t]. A function of the
    token that follows other parameters and is not an action has a conversion
    of its own inside ['f]: [Unit → Tok → Nat], which must be pure as a whole
    too, has [unit -> (token -> Lean_types.Nat.t) unchecked_pure]. *)
external unchecked_pure : 'f -> 'f unchecked_pure = "%identity"

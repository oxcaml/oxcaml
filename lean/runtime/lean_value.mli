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
    too, has [unit -> (token -> Lean_types.Nat.t) unchecked_pure].

    The result is a function that behaves as the argument does, except that the
    program ends if the argument raises an exception, as for an action (see
    {!val-action0}). The same holds for each function that an application of the
    argument returns, so the whole of a function written as
    [fun a -> fun b -> ...] is covered. *)
val unchecked_pure : 'f -> 'f unchecked_pure

(** A function that OxCaml code passes to Lean code as an action of [IO],
    [BaseIO] or [EIO] with no parameter before the token, where ['f] is the type
    of the function. The interface of a Lean module has a type ['f actionN]
    wherever OxCaml code supplies an action, or a function that returns an
    action once it has its parameters. [N] is the number of the parameters
    before the token of the action. The Lean type [BaseIO Nat] is a
    [(token -> Lean_types.Nat.t) action0], and [Nat → BaseIO Nat] is a
    [(Lean_types.Nat.t -> token -> Lean_types.Nat.t) action1]. Where the value
    of an action is itself a function that OxCaml code supplies, that function
    has a conversion of its own: [BaseIO (BaseIO Nat)] is a
    [(token -> (token -> Lean_types.Nat.t) action0) action0]. *)
type 'f action0

(** A function, to be passed to Lean code as an action with no parameter before
    the token. Nothing is required of the function. A function that Lean code
    supplied needs the conversion too, to be passed back.

    The result is a function that applies the argument once it has received all
    the parameters and the token, and not before. For Lean, the application of a
    [Nat → BaseIO Nat] to the number is pure, and compiled code shares or
    repeats it. No code of the argument runs at that point, so a function
    written as [fun n -> incr calls; fun _ -> ...] counts the times that the
    action runs.

    If the argument raises an exception, the program ends
    ([Lean_exit.uncaught_exception]): it prints
    [Lean runtime: an OxCaml function called by Lean code raised], with the
    exception, on standard error, and exits with status 2. Compiled Lean code
    has no exception handlers, so the exception would otherwise abandon the Lean
    code that called the function, with a reference still taken or a [finally]
    not run. An action reports a failure to Lean code by returning an error. An
    asynchronous exception, such as [Sys.Break], is not caught. *)
val action0 : (token -> 'r as 'f) -> 'f action0

(** As {!type-action0}, for an action with 1 parameter before the token. *)
type 'f action1

(** As {!val-action0}, for an action with 1 parameter before the token. *)
val action1 : ('a1 -> token -> 'r as 'f) -> 'f action1

(** As {!type-action0}, for an action with 2 parameters before the token. *)
type 'f action2

(** As {!val-action0}, for an action with 2 parameters before the token. *)
val action2 : ('a1 -> 'a2 -> token -> 'r as 'f) -> 'f action2

(** As {!type-action0}, for an action with 3 parameters before the token. *)
type 'f action3

(** As {!val-action0}, for an action with 3 parameters before the token. *)
val action3 : ('a1 -> 'a2 -> 'a3 -> token -> 'r as 'f) -> 'f action3

(** As {!type-action0}, for an action with 4 parameters before the token. *)
type 'f action4

(** As {!val-action0}, for an action with 4 parameters before the token. *)
val action4 : ('a1 -> 'a2 -> 'a3 -> 'a4 -> token -> 'r as 'f) -> 'f action4

(** As {!type-action0}, for an action with 5 parameters before the token. *)
type 'f action5

(** As {!val-action0}, for an action with 5 parameters before the token. *)
val action5 :
  ('a1 -> 'a2 -> 'a3 -> 'a4 -> 'a5 -> token -> 'r as 'f) -> 'f action5

(** As {!type-action0}, for an action with 6 parameters before the token. *)
type 'f action6

(** As {!val-action0}, for an action with 6 parameters before the token. *)
val action6 :
  ('a1 -> 'a2 -> 'a3 -> 'a4 -> 'a5 -> 'a6 -> token -> 'r as 'f) -> 'f action6

(** As {!type-action0}, for an action with 7 parameters before the token. *)
type 'f action7

(** As {!val-action0}, for an action with 7 parameters before the token. *)
val action7 :
  ('a1 -> 'a2 -> 'a3 -> 'a4 -> 'a5 -> 'a6 -> 'a7 -> token -> 'r as 'f) ->
  'f action7

(** As {!type-action0}, for an action with 8 parameters before the token. *)
type 'f action8

(** As {!val-action0}, for an action with 8 parameters before the token. *)
val action8 :
  ('a1 -> 'a2 -> 'a3 -> 'a4 -> 'a5 -> 'a6 -> 'a7 -> 'a8 -> token -> 'r as 'f) ->
  'f action8

(** As {!type-action0}, for an action with 9 parameters before the token. *)
type 'f action9

(** As {!val-action0}, for an action with 9 parameters before the token. *)
val action9 :
  ('a1 -> 'a2 -> 'a3 -> 'a4 -> 'a5 -> 'a6 -> 'a7 -> 'a8 -> 'a9 -> token -> 'r
   as
   'f) ->
  'f action9

(** As {!type-action0}, for an action with 10 parameters before the token. *)
type 'f action10

(** As {!val-action0}, for an action with 10 parameters before the token. *)
val action10 :
  ('a1 ->
   'a2 ->
   'a3 ->
   'a4 ->
   'a5 ->
   'a6 ->
   'a7 ->
   'a8 ->
   'a9 ->
   'a10 ->
   token ->
   'r
   as
   'f) ->
  'f action10

(** As {!type-action0}, for an action with 11 parameters before the token. *)
type 'f action11

(** As {!val-action0}, for an action with 11 parameters before the token. *)
val action11 :
  ('a1 ->
   'a2 ->
   'a3 ->
   'a4 ->
   'a5 ->
   'a6 ->
   'a7 ->
   'a8 ->
   'a9 ->
   'a10 ->
   'a11 ->
   token ->
   'r
   as
   'f) ->
  'f action11

(** As {!type-action0}, for an action with 12 parameters before the token. *)
type 'f action12

(** As {!val-action0}, for an action with 12 parameters before the token. *)
val action12 :
  ('a1 ->
   'a2 ->
   'a3 ->
   'a4 ->
   'a5 ->
   'a6 ->
   'a7 ->
   'a8 ->
   'a9 ->
   'a10 ->
   'a11 ->
   'a12 ->
   token ->
   'r
   as
   'f) ->
  'f action12

(** As {!type-action0}, for an action with 13 parameters before the token. *)
type 'f action13

(** As {!val-action0}, for an action with 13 parameters before the token. *)
val action13 :
  ('a1 ->
   'a2 ->
   'a3 ->
   'a4 ->
   'a5 ->
   'a6 ->
   'a7 ->
   'a8 ->
   'a9 ->
   'a10 ->
   'a11 ->
   'a12 ->
   'a13 ->
   token ->
   'r
   as
   'f) ->
  'f action13

(** As {!type-action0}, for an action with 14 parameters before the token. *)
type 'f action14

(** As {!val-action0}, for an action with 14 parameters before the token. *)
val action14 :
  ('a1 ->
   'a2 ->
   'a3 ->
   'a4 ->
   'a5 ->
   'a6 ->
   'a7 ->
   'a8 ->
   'a9 ->
   'a10 ->
   'a11 ->
   'a12 ->
   'a13 ->
   'a14 ->
   token ->
   'r
   as
   'f) ->
  'f action14

(** As {!type-action0}, for an action with 15 parameters before the token. *)
type 'f action15

(** As {!val-action0}, for an action with 15 parameters before the token. *)
val action15 :
  ('a1 ->
   'a2 ->
   'a3 ->
   'a4 ->
   'a5 ->
   'a6 ->
   'a7 ->
   'a8 ->
   'a9 ->
   'a10 ->
   'a11 ->
   'a12 ->
   'a13 ->
   'a14 ->
   'a15 ->
   token ->
   'r
   as
   'f) ->
  'f action15

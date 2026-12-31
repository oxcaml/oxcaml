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

type t = Obj.t

external to_obj : t -> Obj.t @@ portable = "%identity"

external unsafe_from_obj : Obj.t -> t @@ portable = "%obj_magic"

type unchecked = t

external unchecked : t -> unchecked @@ portable = "%identity"

type token = t

let token = Obj.magic_portable (Obj.repr ())

type erased = t

(* Compiled Lean code defines such a closure in each unit that creates an
   erased value (see [Lcnf_acc.erased] in the translator). *)
let rec erased_closure (_ : Obj.t) : Obj.t = Obj.repr erased_closure

let erased = Obj.magic_portable (Obj.repr erased_closure)

type 'f unchecked_pure = 'f

external unchecked_pure : 'f -> 'f unchecked_pure @@ portable = "%identity"

(* Actions. The wrapper of an action with [n] parameters before the token is one
   closure of [n + 1] parameters. Applied to fewer arguments it only builds a
   partial application, so no code of the client runs before the token
   arrives. *)

type 'f action0 = 'f

let action0 f =
 fun token -> try f token with exn -> Lean_exit.uncaught_exception exn

type 'f action1 = 'f

let action1 f =
 fun a1 token -> try f a1 token with exn -> Lean_exit.uncaught_exception exn

type 'f action2 = 'f

let action2 f =
 fun a1 a2 token ->
  try f a1 a2 token with exn -> Lean_exit.uncaught_exception exn

type 'f action3 = 'f

let action3 f =
 fun a1 a2 a3 token ->
  try f a1 a2 a3 token with exn -> Lean_exit.uncaught_exception exn

type 'f action4 = 'f

let action4 f =
 fun a1 a2 a3 a4 token ->
  try f a1 a2 a3 a4 token with exn -> Lean_exit.uncaught_exception exn

type 'f action5 = 'f

let action5 f =
 fun a1 a2 a3 a4 a5 token ->
  try f a1 a2 a3 a4 a5 token with exn -> Lean_exit.uncaught_exception exn

type 'f action6 = 'f

let action6 f =
 fun a1 a2 a3 a4 a5 a6 token ->
  try f a1 a2 a3 a4 a5 a6 token with exn -> Lean_exit.uncaught_exception exn

type 'f action7 = 'f

let action7 f =
 fun a1 a2 a3 a4 a5 a6 a7 token ->
  try f a1 a2 a3 a4 a5 a6 a7 token
  with exn -> Lean_exit.uncaught_exception exn

type 'f action8 = 'f

let action8 f =
 fun a1 a2 a3 a4 a5 a6 a7 a8 token ->
  try f a1 a2 a3 a4 a5 a6 a7 a8 token
  with exn -> Lean_exit.uncaught_exception exn

type 'f action9 = 'f

let action9 f =
 fun a1 a2 a3 a4 a5 a6 a7 a8 a9 token ->
  try f a1 a2 a3 a4 a5 a6 a7 a8 a9 token
  with exn -> Lean_exit.uncaught_exception exn

type 'f action10 = 'f

let action10 f =
 fun a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 token ->
  try f a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 token
  with exn -> Lean_exit.uncaught_exception exn

type 'f action11 = 'f

let action11 f =
 fun a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 token ->
  try f a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 token
  with exn -> Lean_exit.uncaught_exception exn

type 'f action12 = 'f

let action12 f =
 fun a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 token ->
  try f a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 token
  with exn -> Lean_exit.uncaught_exception exn

type 'f action13 = 'f

let action13 f =
 fun a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 token ->
  try f a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 token
  with exn -> Lean_exit.uncaught_exception exn

type 'f action14 = 'f

let action14 f =
 fun a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 token ->
  try f a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 token
  with exn -> Lean_exit.uncaught_exception exn

type 'f action15 = 'f

let action15 f =
 fun a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 token ->
  try f a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 token
  with exn -> Lean_exit.uncaught_exception exn

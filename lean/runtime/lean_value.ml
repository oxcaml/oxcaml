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

(* The wrapper of a pure function. The type of the function is not known here,
   so the wrapper takes as many parameters as the code of the closure, and wraps
   in the same way a function that an application returns. *)

external header : Obj.t -> nativeint @@ portable = "%get_header"

(* Whether a value is a function: a block with the tag of a closure, or of a
   function inside the block of a set of mutually recursive functions. The tag
   is the low byte of the header. *)
let[@inline] is_function (value : Obj.t) =
  Obj.is_block value
  &&
  let tag = Nativeint.to_int (Nativeint.logand (header value) 0xffn) in
  tag = Obj.closure_tag || tag = Obj.infix_tag

(* The number of parameters of the code of a closure: the top byte of the second
   field of the closure ([Arity_closinfo] in [caml/mlvalues.h]). It is negative
   for a function that takes a tuple. *)
let[@inline] arity (closure : Obj.t) : int =
  (Obj.obj (Obj.field closure 1) : int) asr (Sys.int_size - 8)

let rec protect (f : Obj.t) : Obj.t =
  match arity f with
  | 2 ->
    let f : Obj.t -> Obj.t -> Obj.t = Obj.obj f in
    Obj.repr (fun a b ->
        match f a b with
        | result -> protect_result result
        | exception exn -> Lean_exit.uncaught_exception exn)
  | 3 ->
    let f : Obj.t -> Obj.t -> Obj.t -> Obj.t = Obj.obj f in
    Obj.repr (fun a b c ->
        match f a b c with
        | result -> protect_result result
        | exception exn -> Lean_exit.uncaught_exception exn)
  | 4 ->
    let f : Obj.t -> Obj.t -> Obj.t -> Obj.t -> Obj.t = Obj.obj f in
    Obj.repr (fun a b c d ->
        match f a b c d with
        | result -> protect_result result
        | exception exn -> Lean_exit.uncaught_exception exn)
  | _ ->
    (* One parameter, a tuple, or more parameters than the cases above. The
       function takes one argument at a time, and an application to fewer
       arguments than its code takes returns a function, which is wrapped. *)
    let f : Obj.t -> Obj.t = Obj.obj f in
    Obj.repr (fun a ->
        match f a with
        | result -> protect_result result
        | exception exn -> Lean_exit.uncaught_exception exn)

and protect_result (result : Obj.t) : Obj.t =
  if is_function result then protect result else result

let unchecked_pure (type f) (f : f) : f unchecked_pure =
  let value = Obj.repr f in
  if is_function value then Obj.obj (protect value) else f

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

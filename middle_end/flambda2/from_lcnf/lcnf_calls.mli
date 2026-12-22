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

(** Translation of the uses of declarations and closures, and generation of code
    that fails when it is run. *)

(** A closure, or a function of the runtime. *)
type callee

(** A call, with its callee, its arguments and the type of its result. *)
type call

(** What the application of a declaration or of a closure is translated to. *)
type application = private
  | Call of call  (** A call, whose result is the value of the application. *)
  | Closure_value of callee
      (** A partial application to no arguments, which is the closure itself. *)
  | Load_constant of
      { symbol : Symbol.t;
        ty : Lcnf.ty
      }
      (** The constant is stored, boxed if it is a scalar, in the block bound to
          [symbol]. *)
  | Inline_value of Lcnf.value
      (** A closed term equal to this value, which refers to no variables. *)
  | Force_constant of
      { index : int;
        force : call;
        ty : Lcnf.ty
      }
      (** A use of a {!Lcnf_globals.Lazy_constant}. If the value is not yet
          stored at [index], [force] computes it. *)
  | Failing_application of string
      (** A call that fails with this message when it is run. *)
  | Unsupported_application of string
      (** An application that cannot be translated, for this reason. *)

(** The application of the named declaration to as many arguments as it has
    parameters. *)
val full_application :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.Name.t ->
  Lcnf.arg list ->
  application

(** The application of the named declaration to fewer arguments than it has
    parameters, which creates a closure. With no arguments, the result is the
    closure of the declaration itself. This is not supported unless the
    declaration has a closure that takes and returns values. *)
val partial_application :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  Lcnf.Name.t ->
  Lcnf.arg list ->
  application

(** The application of a closure about which nothing is known. Lean guarantees
    that such calls only pass and return boxed values. *)
val closure_application :
  Lcnf_acc.t -> Lcnf_env.t -> Lcnf.Var.t -> Lcnf.arg list -> application

(** A call of a C function of OxCaml's runtime that takes and returns values. *)
val runtime_c_call : string -> Simple.t list -> call

(** The call that computes a {!Lcnf_globals.Lazy_constant} declared with the
    given name: the [force] of a [Force_constant]. *)
val force_call :
  Lcnf_env.t -> Lcnf.Name.t -> Lcnf_globals.function_identifiers -> call

(** Binds the value of a [Force_constant], in the boxed form in which it is
    stored (see {!Lcnf_names.cells_symbol}). *)
val bind_forced :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  index:int ->
  call ->
  body:(Simple.t -> Flambda2_simplify.Rebuilt_expr.t) ->
  Flambda2_simplify.Rebuilt_expr.t

(** A call of a function that every version of the runtime provides. The
    function takes and returns values. *)
val runtime_helper_call : Lcnf_globals.t -> string -> Simple.t list -> call

(** Binds a literal. If the literal is created by the runtime (a natural number
    too large for an immediate, or a byte array), it is bound to a variable of
    the given name. *)
val bind_literal :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  Lcnf.lit ->
  body:(Simple.t -> Flambda2_simplify.Rebuilt_expr.t) ->
  Flambda2_simplify.Rebuilt_expr.t

(** Binds the closure of a callee. For a function of the runtime, the closure is
    loaded from the runtime's module block. *)
val bind_callee :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  callee ->
  body:(Simple.t -> Flambda2_simplify.Rebuilt_expr.t) ->
  Flambda2_simplify.Rebuilt_expr.t

(** Emits the call, returning to the given continuation. *)
val create_apply :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  call ->
  continuation:Continuation.t ->
  Flambda2_simplify.Rebuilt_expr.t

(** Emits the call, and passes the result to [body] in a variable of the given
    name. *)
val bind_call :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  call ->
  body:(Simple.t -> Flambda2_simplify.Rebuilt_expr.t) ->
  Flambda2_simplify.Rebuilt_expr.t

(** {1 Failing at run time} *)

(** The origin of the code being translated, as printed in messages: its
    declaration and the location of that declaration in the Lean source. *)
val site : Lcnf_env.t -> string

(** Code that fails with the given message, in place of code that returns to the
    return continuation of the environment. *)
val fail :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  Flambda2_simplify.Rebuilt_expr.t

(** As {!fail}, followed by [after] instead. *)
val fail_then :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  after:Flambda2_simplify.Rebuilt_expr.t ->
  Flambda2_simplify.Rebuilt_expr.t

(** Replaces code that cannot be translated. The given reason is recorded with
    {!Lcnf_acc.record_unsupported}, and the generated code fails in the same way
    as {!fail}. *)
val unsupported :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  ('a, Format.formatter, unit, Flambda2_simplify.Rebuilt_expr.t) format4 ->
  'a

(** As {!unsupported}, followed by [after]. *)
val unsupported_then :
  Lcnf_acc.t ->
  Lcnf_globals.t ->
  Lcnf_env.t ->
  after:Flambda2_simplify.Rebuilt_expr.t ->
  ('a, Format.formatter, unit, Flambda2_simplify.Rebuilt_expr.t) format4 ->
  'a

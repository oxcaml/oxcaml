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

(** Applications: what a use of a declaration or of a closure is translated to,
    and code that fails when it is run. *)

module RE = Flambda2_simplify.Rebuilt_expr

(** A closure, or a function of the runtime. *)
type callee

(** A call of a callee, with its arguments and the types of its result. *)
type call

type application = private
  | Call of call
  | Closure_value of callee
      (** A partial application to no arguments: just the closure. *)
  | Load_constant of
      { symbol : Symbol.t;
        ty : Lcnf.ty
      }  (** The constant is held, boxed if it is a scalar, by the symbol. *)
  | Inline_value of Lcnf.value
      (** A closed term that is this value, which refers to no variable. *)
  | Force_constant of
      { index : int;
        force : call;
        ty : Lcnf.ty
      }
      (** A use of a {!Lcnf_globals.Lazy_constant}, which [force] computes if it
          is not yet at [index]. *)
  | Failing_application of string
      (** A call that fails with this message when it is run. *)
  | Unsupported_application of string

(** The application of the named declaration to as many arguments as it has
    parameters. *)
val full_application :
  Lcnf_globals.t -> Lcnf_env.t -> string -> Lcnf.arg list -> application

(** The application of the named declaration to fewer arguments than it has
    parameters, which makes a closure: with no arguments, its closure itself.
    Unsupported unless the declaration has a closure that takes and returns
    values. *)
val partial_application :
  Lcnf_globals.t -> Lcnf_env.t -> string -> Lcnf.arg list -> application

(** The application of a closure about which nothing is known. Lean ensures that
    such calls only pass and return boxed values. *)
val closure_application :
  Lcnf_globals.t -> Lcnf_env.t -> Lcnf.var -> Lcnf.arg list -> application

(** A call of a C function of OxCaml's runtime that takes and returns values. *)
val runtime_c_call : string -> Simple.t list -> call

(** Binds the value of a [Force_constant], as it is kept: see
    {!Lcnf_names.cells_symbol}. *)
val bind_forced :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  index:int ->
  call ->
  body:(Simple.t -> RE.t) ->
  RE.t

(** A call of a function that every version of the runtime has, which takes and
    returns values. *)
val runtime_helper_call : string -> Simple.t list -> call

(** Binds a literal, in a variable of the given name if the runtime makes it (a
    natural number too large for an immediate, a byte array). *)
val bind_literal :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  Lcnf.lit ->
  body:(Simple.t -> RE.t) ->
  RE.t

(** Binds the closure of a callee, loading it from the runtime's module block
    for a function of the runtime. *)
val bind_callee :
  Lcnf_globals.t -> Lcnf_env.t -> callee -> body:(Simple.t -> RE.t) -> RE.t

(** Calls, with the given return continuation. *)
val create_apply :
  Lcnf_globals.t -> Lcnf_env.t -> call -> continuation:Continuation.t -> RE.t

(** Calls, and passes the result to [body] in a variable of the given name. *)
val bind_call :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  string ->
  call ->
  body:(Simple.t -> RE.t) ->
  RE.t

(** {1 Failing at run time} *)

(** Where the code being translated comes from, as messages say it: its
    declaration and the location of that in the Lean source. *)
val site : Lcnf_env.t -> string

(** Code that fails with the given message, in place of code that returns to the
    return continuation of the environment. *)
val fail : Lcnf_globals.t -> Lcnf_env.t -> string -> RE.t

(** As {!fail}, followed by [after] instead. *)
val fail_then : Lcnf_globals.t -> Lcnf_env.t -> string -> after:RE.t -> RE.t

(** Stands for code that cannot be translated, for the reason given: it is
    recorded with {!Lcnf_globals.record_unsupported}, and the code fails as
    {!fail} does. *)
val unsupported :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  ('a, Format.formatter, unit, RE.t) format4 ->
  'a

(** As {!unsupported}, followed by [after]. *)
val unsupported_then :
  Lcnf_globals.t ->
  Lcnf_env.t ->
  after:RE.t ->
  ('a, Format.formatter, unit, RE.t) format4 ->
  'a

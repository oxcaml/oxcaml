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

(** The errors of the translation of LCNF code to Flambda 2. The errors of the
    reader are {!Lcnf.error}.

    These are problems of the input. A condition that the reader rules out is a
    fatal error of the compiler instead. *)

(** An error of the translation. A root is a declaration for which the interface
    of the unit has a value (see {!Lcnf.decl}). *)
type error =
  | Wrong_unit_name of
      { module_name : string;
        expected : string;
        actual : string
      }
      (** The Lean module [module_name] must be compiled as the unit [expected].
      *)
  | Too_many_parameters of
      { decl : Lcnf.Name.t;
        params : int
      }
      (** The declaration [decl] has [params] parameters, which is more than
          [Lambda.max_arity ()], the most that the translator gives one
          function. *)
  | Runtime_lacks of string
      (** The runtime has no function of this name, which the compiler calls. *)
  | Unbound_variable of Lcnf.Var.t
      (** The code uses a variable where it is not bound. *)
  | Unbound_join_point of Lcnf.Var.t
      (** The code jumps to a join point where it is not bound. *)
  | Wrong_number_of_jump_arguments of
      { join_point : Lcnf.Var.t;
        args : int;
        params : int
      }
      (** The code jumps to [join_point], which has [params] parameters, with
          [args] arguments. *)
  | Sproj_with_wrong_base of
      { ctor : Lcnf.ctor;
        base : int
      }
      (** An [Sproj] of a block of [ctor] has the base [base], which is not the
          number of fields that precede the scalar area of [ctor] (see
          {!Lcnf.ctor_scalar_base}). *)
  | Root_without_boxed_version of Lcnf.Name.t
      (** A root that does not take and return only boxed values (see
          {!Lcnf.is_boxed_only}), and whose boxed version the unit does not
          define. *)
  | Root_not_computed of Lcnf.Name.t
      (** A root that is a constant which the unit does not define. *)
  | Root_without_code of Lcnf.Name.t
      (** A root that is imported, or is not defined by Lean code. *)
  | Unsupported_code of
      { module_name : string;
        reasons : string list
      }
      (** Code that cannot be translated, without [-lean-stub-missing-externs].
      *)
  | In_declaration of Lcnf.Name.t * error
      (** An error in the declaration of this name. *)

(** Raised by {!error}, which the translator calls. The location is the one
    given to {!error}. Without one, it is [Location.none] until
    {!in_declaration} or {!in_file} gives the error one. *)
exception Error of Location.t * error

(** Raises {!Error}. Without a location, the error is located by the enclosing
    {!in_declaration} or {!in_file}. *)
val error : ?loc:Location.t -> error -> 'a

(** Runs the function. An error that it raises without a location is reported at
    the location of the declaration, if it has one, and names the declaration.
*)
val in_declaration : Lcnf.decl -> (unit -> 'a) -> 'a

(** Runs the function. An error that still has no location is reported in the
    given file. *)
val in_file : string -> (unit -> 'a) -> 'a

(** Prints the message of an error, for the user of the compiler. The driver
    prints it at the location of {!Error} when that exception is raised. *)
val report_error : Format_doc.formatter -> error -> unit

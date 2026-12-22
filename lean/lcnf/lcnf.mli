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

(** Lean's LCNF intermediate language, as written out by [LcnfExport.lean]. The
    code is taken from the end of the mono phase, after lambda lifting, and has
    been through Lean's [extractClosed], [toImpure] and [explicitBoxing] passes.
    Constructor layouts and boxing are explicit, and there is no reference
    counting. *)

(** The name of a declaration, of a constructor or of an inductive type. *)
module Name : sig
  type t

  (** Names are compared as they are written in the file, and printed as Lean
      prints them. *)
  include Identifiable.S with type t := t

  (** The name as written in the file. Distinct names are written differently.
      The components of a name are separated by dots. A numeric component is
      written in decimal. In a string component, a dot or a backslash is
      preceded by a backslash, and [\#] is prepended if the component consists
      only of digits. The anonymous name is [\@]. *)
  val encoded : t -> string

  (** The name as Lean prints it, for people to read. Most names are unchanged
      from the file. *)
  val display : t -> string
end

type ty =
  | Object
  | Tobject
  | Tagged
  | Erased
  | Void
  | Uint8
  | Uint16
  | Uint32
  | Uint64
  | Usize
  | Float
  | Float32

(** A variable or a join point of the code of a declaration. *)
module Var : sig
  type t

  include Identifiable.S with type t := t

  (** The number of the variable in the file. *)
  val to_int : t -> int
end

type arg =
  | Var of Var.t
  | Erased_arg

type binder = private
  { var : Var.t;
    hint : string;
    ty : ty
  }

(** A constructor, as described by Lean. [cidx] is its index among all
    constructors of its type. [number] is its index among the constructors of
    its type that have fields, if it has fields, and among those that have none
    otherwise.

    A constructor object contains [size] pointer fields, then [usize] word-sized
    scalars, then [ssize] bytes of other scalars. The byte offsets and types of
    the other scalars are given by [scalars], in increasing order of offset. *)
type ctor = private
  { ctor_name : Name.t;
    cidx : int;
    number : int;
    size : int;
    usize : int;
    ssize : int;
    scalars : (int * ty) list
  }

(** An inductive type whose constructors are mentioned by the code, with all of
    its constructors in Lean's order. *)
type inductive = private
  { type_name : Name.t;
    ctors : ctor list
  }

type lit = private
  | Nat of string
  | Str of string
  | Bytes of string  (** A byte array. *)
  | U8 of int
  | U16 of int
  | U32 of int
  | U64 of int64
  | Usize_lit of int64
  | F64 of int64  (** A [Float], by its bits. *)
  | F32 of int32  (** A [Float32], by its bits. *)

type value = private
  | Lit of lit
  | Erased_value
  | Ap of Var.t * arg list  (** Application of a closure. *)
  | Mk of ctor * arg list
  | Plain_object of int * arg list
      (** An object with the given tag that is not a constructor of an inductive
          type. Lean creates these to contain the fields that do not fit into a
          constructor object. *)
  | Oproj of int * Var.t
  | Uproj of int * Var.t
  | Sproj of int * int * Var.t
      (** [Sproj (base, offset, block)] is the scalar at byte [offset] of the
          scalar area of [block]. The constructor of [block] is known from a
          [Mk] or a [Cases]. [base] is the number of fields of that constructor
          that precede the scalar area: its object fields and its word-sized
          scalars. *)
  | Fap of Name.t * arg list  (** Full application of a declaration. *)
  | Pap of Name.t * arg list  (** Partial application of a declaration. *)
  | Box of ty * Var.t
  | Unbox of Var.t

type code = private
  | Let of binder * value * code
  | Jp of Var.t * binder list * code * code
  | Jmp of Var.t * arg list
  | Cases of Var.t * inductive option * alt list
      (** With the type being matched on, if known. *)
  | Ret of Var.t
  | Unreach
  | Uset of Var.t * int * Var.t * code
      (** Sets the word-sized scalar field at the given index of a new block. *)
  | Sset of Var.t * int * Var.t * code
      (** Sets the scalar at the given byte offset of the scalar area of a new
          block. *)

and alt = private
  | Alt of ctor * code
  | Default of code

type body = private
  | Code of code
  | Once of code
      (** A constant whose computation has no effects, and which does not have
          to be computed unless it is used. This is a closed term that Lean
          extracted from the declarations that use it, or a constant scalar that
          Lean boxed. *)
  | Extern of
      { c_name : string;
        lean_library : bool
      }
      (** A function declared with [@[extern "c_name"]]. [lean_library] is
          whether a module of Lean's own libraries declares it. The function is
          then a primitive of Lean's runtime, whatever its name. *)
  | Init of Name.t
      (** A constant whose value is the result of running the named [IO] action
          when the module is initialised. *)
  | Import of string
      (** Defined by the named OxCaml compilation unit, which was compiled from
          another Lean module. *)
  | Extern_unsupported of string

(** Lean's inlining attributes. *)
type inline_attribute =
  | Default_inline
  | Inline
  | Noinline
  | Macro_inline
  | Inline_if_reduce
  | Always_inline

type decl = private
  { name : Name.t;
    is_root : bool;
    params : binder list;
    result : ty;
    loc : Location.t option;
        (** The location of the declaration in the Lean source. For a
            declaration generated by the Lean compiler, this is the location of
            the declaration from which it derives. *)
    inline : inline_attribute;
    boxed_version : Name.t option;
        (** The declaration that Lean generated to call this one with boxed
            arguments and a boxed result, if the file has it. Its name is that
            of this declaration followed by [._boxed]. *)
    body : body
  }

type t = private
  { file : string;  (** The file this was read from. *)
    module_name : string;  (** The Lean module, such as [A.B]. *)
    decls : decl list;
    inductives : inductive list;
    init_order : Name.t list;
        (** The declarations whose initialisation has effects, in the order they
            must be initialised. *)
    missing : Name.t list
  }

val ty_is_scalar : ty -> bool

(** Whether the type is [Void], the type of values that are not passed. *)
val ty_is_void : ty -> bool

(** Whether the constructor has fields of any kind. *)
val ctor_has_fields : ctor -> bool

(** Whether the constructor has scalar fields, word-sized or not. *)
val ctor_has_scalars : ctor -> bool

(** The number of fields of the constructor that precede its scalar area: its
    object fields and its word-sized scalars. *)
val ctor_scalar_base : ctor -> int

(** Whether a declaration takes and returns only boxed values: no parameter or
    result is a scalar, and no parameter is [Void]. *)
val is_boxed_only : decl -> bool

(** Reads a file, and checks the syntax of each form. Also checks the following
    properties, on which the translator relies:
    - the declarations, types and constructors have distinct names;
    - the types and constructors named by the code are in the file;
    - a constructor with scalar fields has no more object fields than an OxCaml
      block can have values before its scalars;
    - each variable is bound once in a declaration;
    - a scalar literal has the type of the variable that it is bound to;
    - the scalar fields set after an allocation match the layout of the
      constructor;
    - applications have the arities of the declarations that they apply;
    - a closure is applied to at least one argument;
    - an initialiser takes one parameter;
    - a match has at most one alternative for each constructor of its type;
    - [init_order] names declarations of the file.

    Raises {!Error} at the offending form if the file cannot be read or fails
    one of these checks. There is no check that variables are used in their
    scope, or at the types at which they are bound. *)
val read_file : string -> t

(** {1 Errors} *)

(** In the errors, [found] is the outline of the offending form. *)
type error =
  | Cannot_read of string  (** With the message of the system. *)
  | Unterminated_string
  | Invalid_hex_escape
  | Unknown_escape
  | Unclosed_list
  | Unmatched_parenthesis
  | Expected of
      { expected : string;
        found : string
      }  (** A form that the grammar does not allow. *)
  | Out_of_range of
      { what : string;
        max : int;
        found : int
      }
  | Unknown_type_name of string  (** Not the name of a {!ty}. *)
  | Scalar_field_of_wrong_type of
      { offset : int;
        ty : ty
      }
  | Scalar_field_out_of_place of
      { offset : int;
        ty : ty;
        ssize : int
      }
  | Constructor_out_of_order of
      { ctor : Name.t;
        cidx : int;
        position : int
      }
  | Too_many_constructors_with_fields of
      { type_name : Name.t;
        count : int
      }
  | Too_many_fields_before_scalars of
      { ctor : Name.t;
        type_name : Name.t;
        size : int
      }
  | Variable_bound_twice of Var.t
  | Unknown_constructor of Name.t
  | Unknown_type of Name.t
  | Unknown_declaration of Name.t
  | Closure_applied_to_no_arguments of Var.t
  | Wrong_number_of_fields of
      { ctor : ctor;
        found : int
      }
  | Wrong_number_of_arguments of
      { callee : Name.t;
        params : int;
        found : int
      }
  | Partial_application_to_all_arguments of
      { callee : Name.t;
        args : int;
        params : int
      }
  | Partial_application_of_unboxed of Name.t
  | Uset_of_unallocated of Var.t
  | Uset_out_of_range of
      { index : int;
        ctor : ctor
      }
  | Field_set_twice of
      { index : int;
        var : Var.t
      }
  | Sset_of_unallocated of Var.t
  | Sset_with_wrong_base of
      { ctor : ctor;
        base : int
      }
  | Sset_of_missing_scalar of
      { ctor : ctor;
        ty : ty;
        offset : int
      }
  | Scalar_set_twice of
      { offset : int;
        var : Var.t
      }
  | Literal_of_wrong_type of
      { literal : ty;
        var : Var.t;
        ty : ty
      }
  | Duplicate_alternative of Name.t
  | Alternative_of_other_type of
      { ctor : Name.t;
        ctor_type : Name.t;
        type_name : Name.t
      }
  | Duplicate_default
  | Unexpected_parameters of
      { what : string;
        count : int
      }
  | Wrong_initialiser_arity of
      { initialiser : Name.t;
        params : int
      }
  | Given_twice of
      { what : string;
        name : Name.t;
        first_line : int
      }
  | Duplicate_init_order
  | Declared_and_missing of Name.t
  | Init_order_of_undeclared of Name.t
  | Wrong_version of string  (** With the version of the file. *)
  | Not_an_lcnf_file of string option
      (** With the first form of the file, if it has one. *)
  | In_declaration of Name.t * error

exception Error of Location.t * error

val report_error : Format_doc.formatter -> error -> unit

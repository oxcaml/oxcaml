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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Lean's LCNF intermediate language, as written out by [LcnfExport.lean]. The
    code is taken from the end of the mono phase, after lambda lifting, and has
    been through Lean's [extractClosed], [toImpure] and [explicitBoxing] passes.
    Constructor layouts and boxing are explicit, and there is no reference
    counting. *)

(** The name of the OxCaml compilation unit for the Lean module whose name has
    the given components: the components separated by double underscores, with a
    capital first letter. *)
val unit_name_of_components : string list -> string

(** The name of a declaration, of a constructor or of an inductive type. *)
module Name : sig
  (** A Lean name, kept as the bytes that its string in the file denotes (see
      {!encoded}). *)
  type t

  (** Names are compared as they are written in the file, and printed as Lean
      prints them without quoting their components. *)
  include Identifiable.S with type t := t

  (** The name as written in the file. Distinct names are written differently.
      The components of a name are separated by dots. A numeric component is
      written in decimal. In a string component, a dot or a backslash is
      preceded by a backslash, and [\#] is prepended if the component consists
      only of digits. The anonymous name is [\@]. *)
  val encoded : t -> string

  (** The name as Lean prints it without quoting its components, for people to
      read. Two names can therefore have the same printed form. Most names are
      unchanged from the file. *)
  val display : t -> string
end

(** The type that Lean's compiler gives to a variable, to the result of a
    declaration or to a scalar field. The types from [Uint8] on are the types of
    scalars (see {!ty_is_scalar}). *)
type ty =
  | Object  (** Lean's [obj]: a pointer to an object. *)
  | Tobject  (** Lean's [tobj]: a value of type [obj] or of type [tagged]. *)
  | Tagged
      (** Lean's [tagged]: a value that Lean represents as a tagged pointer,
          which points to no object. *)
  | Erased
      (** Lean's [lcErased]: a value that Lean erased, such as a type or a
          proof. *)
  | Void
      (** Lean's [lcVoid]: the type of values that are not passed, such as the
          state of [IO]. *)
  | Uint8
  | Uint16
  | Uint32
  | Uint64
  | Usize  (** Lean's [USize]: an unsigned integer of the size of a word. *)
  | Float  (** Lean's [Float]: a floating-point number of 64 bits. *)
  | Float32  (** Lean's [Float32]: a floating-point number of 32 bits. *)

(** A variable or a join point of the code of a declaration. *)
module Var : sig
  (** A variable or a join point, identified by its number in the file. *)
  type t

  include Identifiable.S with type t := t

  (** The number of the variable in the file. *)
  val to_int : t -> int
end

(** An argument of an application, of a constructor or of a jump. *)
type arg =
  | Var of Var.t
  | Erased_arg  (** A value that Lean erased, such as a type or a proof. *)

(** The binding of a variable or of a parameter, with its type. [hint] is the
    name that Lean gives to the variable, for people to read. It does not
    identify the variable. *)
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

(** A literal. *)
type lit = private
  | Nat of string  (** A natural number, by its decimal digits. *)
  | Str of string
  | Bytes of string  (** A byte array. *)
  | U8 of int
  | U16 of int
  | U32 of int
  | U64 of int64  (** A [UInt64], as the [int64] that has the same bits. *)
  | Usize_lit of int64  (** A [USize], as the [int64] that has the same bits. *)
  | F64 of int64  (** A [Float], by its bits. *)
  | F32 of int32  (** A [Float32], by its bits. *)

(** The value that a [Let] binds a variable to. *)
type value = private
  | Lit of lit
  | Erased_value  (** A value that Lean erased, such as a type or a proof. *)
  | Ap of Var.t * arg list  (** Application of a closure. *)
  | Mk of ctor * arg list
      (** A value of the constructor, built with its object fields. The [Uset]
          and [Sset] that follow set its scalar fields, except those whose value
          Lean erased, which the translator sets to zero. *)
  | Plain_object of int * arg list
      (** An object with the given tag that is not a constructor of an inductive
          type. Lean creates these to contain the fields that do not fit into a
          constructor object. *)
  | Oproj of int * Var.t  (** The object field at the given index of a block. *)
  | Uproj of int * Var.t
      (** The word-sized scalar field at the given index of a block. The index
          counts the object fields, which come first. *)
  | Sproj of int * int * Var.t
      (** [Sproj (base, offset, block)] is the scalar at byte [offset] of the
          scalar area of [block]. The constructor of [block] is known from a
          [Mk] or a [Cases]. [base] is the number of fields of that constructor
          that precede the scalar area: its object fields and its word-sized
          scalars. *)
  | Fap of Name.t * arg list  (** Full application of a declaration. *)
  | Pap of Name.t * arg list  (** Partial application of a declaration. *)
  | Box of ty * Var.t
      (** The boxed form of the value of a variable, which is a scalar of the
          given type. *)
  | Unbox of Var.t
      (** The scalar that the boxed value of a variable contains. Its type is
          that of the variable being bound. *)

(** The code of a declaration, of a join point or of an alternative of a match.
*)
type code = private
  | Let of binder * value * code
      (** Binds a variable to a value in the code that follows. *)
  | Jp of Var.t * binder list * code * code
      (** [Jp (j, params, body, k)] declares the join point [j], with the
          parameters [params] and the code [body], in the code [k]. *)
  | Jmp of Var.t * arg list
      (** A jump to a join point, with the arguments for its parameters. *)
  | Cases of Var.t * inductive option * alt list
      (** With the type being matched on, if known. *)
  | Ret of Var.t  (** Returns the value of a variable. *)
  | Unreach  (** Code that Lean's compiler found to be unreachable. *)
  | Uset of Var.t * int * Var.t * code
      (** Sets the word-sized scalar field at the given index of a new block. *)
  | Sset of Var.t * int * Var.t * code
      (** Sets the scalar at the given byte offset of the scalar area of a new
          block. *)

(** An alternative of a match. *)
and alt = private
  | Alt of ctor * code  (** The code for the values of a constructor. *)
  | Default of code
      (** The code for the values of the constructors that have no alternative.
      *)

(** What defines a declaration. *)
type body = private
  | Code of code
      (** The code of a function, or of a constant if the declaration has no
          parameters. *)
  | Once of code
      (** A constant whose computation Lean treats as pure, and which does not
          have to be computed unless it is used. This is a closed term that Lean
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
      (** An external declaration, a function or a constant, that is not
          declared with the name of a C function. The string is the reason for
          which it is unsupported, worded to follow the name of the declaration.
      *)

(** Lean's inlining attributes. *)
type inline_attribute =
  | Default_inline
  | Inline
  | Noinline
  | Macro_inline
  | Inline_if_reduce
  | Always_inline

(** A declaration: a function if it has parameters, and a constant otherwise. *)
type decl = private
  { name : Name.t;
    is_root : bool;
        (** Whether the interface of the unit has a value for the declaration.
        *)
    params : binder list;
    result : ty;
        (** The type of the result of the function, or of the constant. *)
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

(** The contents of an LCNF file, which has the code of one Lean module. *)
type t = private
  { file : string;  (** The file this was read from. *)
    module_name : string;  (** The Lean module, such as [A.B]. *)
    decls : decl list;  (** The declarations, in the order of the file. *)
    inductives : inductive list;
    init_order : Name.t list;
        (** The declarations whose initialisation has effects, in the order they
            must be initialised. *)
    missing : Name.t list
        (** The declarations that the code names and for which Lean provided no
            code. *)
  }

(** Whether the type is a type of scalars: an unsigned integer or a
    floating-point number. A value of such a type is not boxed. *)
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

(** Raised by {!read_file}, with the location of the offending form. The
    location is that of the file if the file cannot be read. *)
exception Error of Location.t * error

(** Prints the message of an error, for the user of the compiler. The driver
    prints it at the location of {!Error} when that exception is raised. *)
val report_error : Format_doc.formatter -> error -> unit

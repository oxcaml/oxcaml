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

type var = int

type arg =
  | Var of var
  | Erased_arg

type binder = private
  { var : var;
    hint : string;
    ty : ty
  }

(** A constructor, as described by Lean. [cidx] is its index among all
    constructors of its type.

    A constructor object contains [size] pointer fields, then [usize] word-sized
    scalars, then [ssize] bytes of other scalars. The byte offsets and types of
    the other scalars are given by [scalars], in increasing order of offset. *)
type ctor = private
  { ctor_name : string;
    cidx : int;
    size : int;
    usize : int;
    ssize : int;
    scalars : (int * ty) list
  }

(** An inductive type whose constructors are mentioned by the code, with all of
    its constructors in Lean's order. Code refers to constructors by name. *)
type inductive = private
  { type_name : string;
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

type value =
  | Lit of lit
  | Erased_value
  | Ap of var * arg list  (** Application of a closure. *)
  | Mk of string * arg list
  | Plain_object of int * arg list
      (** An object with the given tag that is not a constructor of an inductive
          type. Lean creates these to contain the fields that do not fit into a
          constructor object. *)
  | Oproj of int * var
  | Uproj of int * var
  | Sproj of int * int * var
      (** [Sproj (base, offset, block)] is the scalar at byte [offset] of the
          scalar area of [block]. The constructor of [block] is known from a
          [Mk] or a [Cases]. [base] is the number of fields of that constructor
          that precede the scalar area: its object fields and its word-sized
          scalars. *)
  | Fap of string * arg list  (** Full application of a declaration. *)
  | Pap of string * arg list  (** Partial application of a declaration. *)
  | Box of ty * var
  | Unbox of var
  | Ctor_index of string * var
      (** The index of the constructor of a variable of the named type among all
          constructors of that type, as a natural number. *)

type code =
  | Let of binder * value * code
  | Jp of var * binder list * code * code
  | Jmp of var * arg list
  | Cases of var * string option * alt list
      (** With the name of the type being matched on, if known. *)
  | Ret of var
  | Unreach
  | Uset of var * int * var * code
      (** Sets the word-sized scalar field at the given index of a new block. *)
  | Sset of var * int * var * code
      (** Sets the scalar at the given byte offset of the scalar area of a new
          block. *)

and alt =
  | Alt of string * code
  | Default of code

type body =
  | Code of code
  | Once of code
      (** A closed term that Lean extracted from the declarations that use it.
          This is a constant whose computation has no effects, and which does
          not have to be computed unless it is used. *)
  | Extern of string
  | Init of string
      (** A constant whose value is the result of running the named [IO] action
          when the module is initialised. *)
  | Import of string
      (** Defined by the named OxCaml compilation unit, which was compiled from
          another Lean module. *)
  | Extern_unsupported of string

(** A source range: lines are counted from 1, columns from 0. *)
type location = private
  { file : string;
    line : int;
    column : int;
    end_line : int;
    end_column : int
  }

(** Lean's inlining attributes. *)
type inline_attribute =
  | Default_inline
  | Inline
  | Noinline
  | Macro_inline
  | Inline_if_reduce
  | Always_inline

type decl =
  { name : string;
    is_root : bool;
    params : binder list;
    result : ty;
    loc : location option;
        (** For a declaration generated by the Lean compiler, the location of
            the declaration from which it derives. *)
    inline : inline_attribute;
    body : body
  }

type t = private
  { file : string;  (** The file this was read from. *)
    module_name : string;  (** The Lean module, such as [A.B]. *)
    decls : decl list;
    inductives : inductive list;
    init_order : string list;
        (** The declarations whose initialisation has effects, in the order they
            must be initialised. *)
    missing : string list
  }

(** The names of declarations, constructors and types are Lean names, written so
    that distinct names remain distinct. The components are separated by dots. A
    numeric component is written in decimal. In a string component, a dot or a
    backslash is preceded by a backslash, and [\#] is prepended if the component
    consists only of digits. The anonymous name is [\@].

    This function returns a name as Lean prints it, for people to read. Most
    names are unchanged. *)
val display_name : string -> string

val ty_is_scalar : ty -> bool

(** Whether a declaration takes and returns only boxed values: no parameter or
    result is a scalar, and no parameter is [Void]. *)
val is_boxed_only : decl -> bool

(** A parameter that does not come from a file, for a declaration synthesised by
    the translator. *)
val synthetic_param : hint:string -> ty -> binder

(** Raised for input that cannot be compiled. *)
exception Error of string

val error : ('a, Format.formatter, unit, 'b) format4 -> 'a

(** Runs the function, adding the name of the declaration to any {!Error}. *)
val in_declaration : string -> (unit -> 'a) -> 'a

(** Runs the function, reporting any {!Error} as an error in [file] to the user
    of the compiler. *)
val report_errors : file:string -> (unit -> 'a) -> 'a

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

    Errors are reported at the offending form. There is no check that variables
    are used in their scope, or at the types at which they are bound. *)
val read_file : string -> t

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

(** The description of the interface of a unit, as written by the exporter (see
    [describeInterface] in LcnfInterface.lean). The description records what the
    exporter decided for each type and each value of a Lean module. It contains
    no OxCaml name: the driver chooses the names and writes the interface (see
    [Lean_interface]).

    The [.lean-deps] file of a unit starts with the modules on which the unit
    depends, one to a line. The sections of the file follow, from the first line
    that begins with a parenthesis. Each section is a list that starts with an
    atom, the name of the section. The description is the section [interface]:

    {v
    (interface MODULE
    (type NAME (PARAMETER ...) KIND) ...
    (value NAME (BINDER ...) TYPE) ...)

    KIND ::= abstract
           | (variant VISIBILITY [unboxed] (CONSTRUCTOR TYPE ...) ...)
           | (record VISIBILITY [unboxed] (FIELD TYPE) ...)
    VISIBILITY ::= public | private
    TYPE ::= (var INDEX) | TAG | (TAG TYPE ...) | (tuple TYPE TYPE ...)
           | (arrow TYPE ... TYPE) | (declared MODULE NAME TYPE ...)
    v}

    A name is a quoted Lean name, written as in an [.lcnf] file (see
    {!Lcnf.Name.encoded}). *)

(** A component of a Lean name: a string, or a number in decimal. *)
type component =
  | Str of string
  | Num of string

(** A Lean name: its components, the outermost first. The anonymous name has no
    component. *)
type name = component list

(** The built-in types. *)
type builtin =
  | Object  (** A Lean value of any type, which Lean code supplies. *)
  | Unchecked  (** A Lean value of any type, which OxCaml code supplies. *)
  | Unchecked_pure
      (** A pure function that OxCaml code supplies. Its parameter is the type
          of the function. *)
  | Action of int
      (** An action that OxCaml code supplies, with the given number of
          parameters before its token, from 0 to 15. Its parameter is the type
          of the function. *)
  | Unit  (** Lean's [Unit]. *)
  | Token
      (** The token of the state of [IO], in every position: the parameter of an
          action, the parameter of a function that is not an action, or the
          result of a function. *)
  | Erased
      (** A value that is erased at run time and is neither a proof nor a token:
          a type or a family of types. *)
  | Real_world
      (** The state of [IO], as an argument of a type that has the state of [ST]
          as a parameter. No value has this type. *)
  | Nat
  | Int
  | Char
  | String
  | Bool
  | Float
  | Float32
  | Uint8
  | Uint16
  | Uint32
  | Uint64
  | Usize
  | Int8
  | Int16
  | Int32
  | Byte_array
  | Float_array
  | Unboxed_float
  | Unboxed_float32
  | Unboxed_uint64
  | Unboxed_usize
  | Unboxed_small
      (** An unboxed field that contains a [Bool], a [Char], an enumeration or
          an integer of at most 32 bits. *)
  | Array
  | Thunk
  | Task
  | List
  | Option
  | Result
      (** The result of an [IO] action: the type of its value, then the type of
          its error. *)

(** All the built-in types. *)
val builtins : builtin list

(** A type, in the declaration of a type or as the type of a value. *)
type ty = private
  | Var of int
      (** The type variable of a parameter of the type being declared, or of a
          binder of the value, counted from zero. *)
  | Builtin of builtin * ty list
      (** A built-in type, applied to its parameters. *)
  | Declared of
      { module_name : name;
        type_name : name;
        args : ty list
      }
      (** A type that the interface of the unit of a module declares, applied to
          its parameters. *)
  | Tuple of ty list  (** A tuple of at least two types. *)
  | Arrow of ty * ty
      (** A function from values of the first type to values of the second. *)

(** Whether OxCaml code can build the values of a variant or of a record. *)
type visibility =
  | Public  (** OxCaml code builds and reads the values of the type. *)
  | Private
      (** OxCaml code reads the values of the type, and only Lean code builds
          them. *)

(** Whether a variant or a record has the attribute [[@@unboxed]]. *)
type representation =
  | Boxed  (** The type does not have the attribute. *)
  | Unboxed
      (** A structure that Lean represents by its only field. Its type has the
          attribute [[@@unboxed]]. *)

(** How the interface declares a type. *)
type kind = private
  | Abstract  (** The type is abstract. *)
  | Variant of visibility * representation * (name * ty list) list
      (** The constructors, with the types of their fields. *)
  | Record of visibility * representation * (name * ty) list
      (** The fields, with their types. *)

(** The declaration of a type. *)
type type_decl

(** The Lean name of a type. *)
val type_name : type_decl -> name

(** The Lean names of the parameters of a type. *)
val params : type_decl -> name list

(** How a type is declared: as an abstract type, a variant or a record. *)
val kind : type_decl -> kind

(** A value of an interface. *)
type value

(** The Lean name of a value. *)
val value_name : value -> name

(** The Lean names of the binders of a value that have type variables. They are
    only listed if the type of the value has a type variable. *)
val binders : value -> name list

(** The type of a value. [Var i] in it is the type variable of the binder at
    position [i] of {!binders}. *)
val value_type : value -> ty

(** The description of the interface of a unit. *)
type t

(** The Lean name of the module that a description describes. *)
val module_name : t -> name

(** The types of a description, in the order of their declarations in the
    interface, where they form one recursive group. *)
val types : t -> type_decl list

(** The values of a description, in the order of the interface. *)
val values : t -> value list

(** The errors of a [.lean-deps] file from which no description can be read. *)
type error =
  | Cannot_read of string
      (** The file cannot be read. With the message of the system. *)
  | No_description  (** The file has no section [interface]. *)
  | Second_description  (** The file has more than one section [interface]. *)
  | Not_an_sexp
      (** The sections of the file are not a sequence of s-expressions. *)
  | Repeated_name
      (** Two types, two values, two constructors of a variant or two fields of
          a record have the same name. *)
  | Expected of
      { expected : string;
        found : string
      }
      (** A form that the grammar does not allow. [found] is the outline of the
          form. *)
  | Unbound_variable of
      { index : int;
        bound : int
      }
      (** The type variable [index] is used where [bound] type variables are in
          scope. *)

(** Raised by {!read}, with the location of the offending text. The location is
    that of the file if the file cannot be read or has no description. *)
exception Error of Location.t * error

(** Prints the message of an error, for the user of the compiler. The driver
    prints it at the location of {!Error} when that exception is raised. *)
val report_error : Format_doc.formatter -> error -> unit

(** The description in a [.lean-deps] file. Raises {!Error} if the file has no
    description, more than one, or a description that the exporter of this
    compiler did not write. *)
val read : string -> t

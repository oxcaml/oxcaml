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
  | Unit  (** A value that is erased at run time. *)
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

type ty = private
  | Var of int
      (** The type variable of a parameter of the type being declared, or of a
          binder of the value, counted from zero. *)
  | Builtin of builtin * ty list
  | Declared of
      { module_name : name;
        type_name : name;
        args : ty list
      }
      (** A type that the interface of the unit of a module declares, applied to
          its parameters. *)
  | Tuple of ty list
  | Arrow of ty * ty

type visibility =
  | Public
  | Private
      (** OxCaml code reads the values of the type, and only Lean code builds
          them. *)

type representation =
  | Boxed
  | Unboxed
      (** A structure that Lean represents by its only field. Its type has the
          attribute [[@@unboxed]]. *)

type kind = private
  | Abstract
  | Variant of visibility * representation * (name * ty list) list
      (** The constructors, with the types of their fields. *)
  | Record of visibility * representation * (name * ty) list

(** The declaration of a type. *)
type type_decl

(** The Lean name of a type. *)
val type_name : type_decl -> name

(** The Lean names of the parameters of a type. *)
val params : type_decl -> name list

val kind : type_decl -> kind

(** A value of an interface. *)
type value

(** The Lean name of a value. *)
val value_name : value -> name

(** The Lean names of the binders of a value that have type variables. They are
    only listed if the type of the value has a type variable. *)
val binders : value -> name list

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

type error =
  | Cannot_read of string
  | No_description
  | Second_description
  | Not_an_sexp
  | Expected of
      { expected : string;
        found : string
      }
  | Unbound_variable of
      { index : int;
        bound : int
      }

exception Error of Location.t * error

val report_error : Format_doc.formatter -> error -> unit

(** The description in a [.lean-deps] file. Raises {!Error} if the file has no
    description, more than one, or a description that the exporter of this
    compiler did not write. *)
val read : string -> t

(** The module that the description in a [.lean-deps] file describes, and the
    types of the description, in order. Raises {!Error} as {!read} does. *)
val read_types : string -> name * type_decl list

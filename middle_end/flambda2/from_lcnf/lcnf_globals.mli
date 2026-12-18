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

(** What is known throughout the translation of a unit: its declarations and
    those it refers to, the constructors of the inductive types, and what the
    translation has come across so far. *)

type global = private
  | Function of
      { decl : Lcnf.decl;
        code_id : Code_id.t;
        function_slot : Function_slot.t;
        closure_symbol : Symbol.t
      }
  | Constant of
      { decl : Lcnf.decl;
        symbol : Symbol.t
      }
      (** A constant of this unit or of another one, computed when its unit is
          initialised. A closed term is one of these if it is made of literals
          and constructors only: it is then static data. *)
  | Inlined_constant of
      { decl : Lcnf.decl;
        value : Lcnf.value
      }
      (** A closed term that is a literal, a constructor without fields or a
          function: each use is that value. *)
  | Lazy_constant of
      { decl : Lcnf.decl;
        index : int;
        force_decl : Lcnf.decl;
        code_id : Code_id.t;
        function_slot : Function_slot.t;
        closure_symbol : Symbol.t
      }
      (** A closed term that is computed when it is first used, by the function
          described here, which takes nothing and returns the value boxed;
          [index] is where it is then kept in the unit's array of such
          constants. *)
  | Recomputed_constant of
      { decl : Lcnf.decl;
        compute_decl : Lcnf.decl;
        code_id : Code_id.t;
        function_slot : Function_slot.t;
        closure_symbol : Symbol.t
      }
      (** A closed term that only applies cheap functions of the runtime, which
          have no effects, to literals: it is computed at each use, by the
          function described here, which takes nothing and is always inlined, so
          that the optimiser sees its value instead of a load. *)
  | Imported of
      { decl : Lcnf.decl;
        closure_symbol : Symbol.t
      }  (** A function compiled from another Lean module. *)
  | Runtime of
      { decl : Lcnf.decl;
        field : int
      }
      (** A function of the Lean runtime implemented in OxCaml: a field of the
          [Lean_runtime] module. *)
  | External of
      { decl : Lcnf.decl;
        symbol : Symbol.t
      }  (** A C function. *)
  | Missing_extern of
      { decl : Lcnf.decl;
        c_name : string
      }
      (** A function that the Lean runtime lacks, under
          [-lean-stub-missing-externs]: calling it fails. *)
  | Missing_declaration
      (** A declaration that the exporter found no code for: calling it fails.
      *)
  | Unsupported_global of string

(** The globals of a unit, and what the translation has come across so far. *)
type t

(** Classifies the declarations of a unit's file and numbers the constructors of
    its inductive types. *)
val create :
  machine_width:Target_system.Machine_width.t ->
  compilation_unit:Compilation_unit.t ->
  Lcnf.t ->
  t

(** The target's word size. *)
val machine_width : t -> Target_system.Machine_width.t

(** The unit being compiled. *)
val compilation_unit : t -> Compilation_unit.t

(** The globals of the unit, by name of declaration. *)
val globals : t -> global Misc.Stdlib.String.Map.t

(** The number of [Lazy_constant] globals. *)
val lazy_count : t -> int

(** The declarations of the unit, in the order they are defined. *)
val components : t -> Lcnf_dependencies.component list

(** The code of the closure of {!erased}. *)
val erased_code_id : t -> Code_id.t

(** The function slot of the closure of {!erased}. *)
val erased_function_slot : t -> Function_slot.t

(** The symbol of the closure of {!erased}. *)
val erased_symbol : t -> Symbol.t

(** The global of a declaration, by name. *)
val find_global : t -> string -> global option

(** The global of a declaration of the unit's file. *)
val global_of_decl : t -> Lcnf.decl -> global

(** A constructor, by name. *)
val find_ctor : t -> string -> Lcnf_ctor.t option

(** All constructors of a type that is in the table of inductive types. *)
val find_inductive : t -> string -> Lcnf_ctor.t list option

(** As {!find_inductive}, with no constructors if the type is not in the table.
*)
val ctors_of_type : t -> string -> Lcnf_ctor.t list

(** An integer of the target. *)
val target_int : t -> int -> Target_ocaml_int.t

(** The tagged immediate of an integer. *)
val tagged_int : t -> int -> Simple.t

(** What stands for the values that Lean erases (types, proofs): a closure that
    takes one argument and returns itself. Lean code may apply such a value, to
    any number of arguments, and expects it back. The unit will then define the
    closure. *)
val erased : t -> Simple.t

(** Whether a literal is a constant of Flambda 2 or static data: the others are
    made by the runtime. *)
val is_static_literal : Lcnf.lit -> bool

(** The symbol of a string literal, which {!strings} will then include. *)
val string_symbol : t -> string -> Symbol.t

(** The string literals met so far, with their symbols. *)
val strings : t -> (string * Symbol.t) list

(** Notes that the unit has code that cannot be translated, for the reason
    given. *)
val record_unsupported : t -> string -> unit

(** The reasons recorded, first first. *)
val unsupported : t -> string list

(** Notes that the unit refers to the [Lean_runtime] module. *)
val record_runtime_use : t -> unit

(** Whether {!record_runtime_use} was called. *)
val runtime_used : t -> bool

(** Whether the unit has to define the closure of [erased]. *)
val erased_used : t -> bool

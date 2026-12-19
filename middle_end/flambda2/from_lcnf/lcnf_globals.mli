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

(** Information available throughout the translation of a unit: its declarations
    and those that it refers to, the constructors of the inductive types, and
    the facts recorded so far during the translation. *)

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
      (** A constant of this unit or of another, computed when its unit is
          initialised. A closed term made only of literals and constructors is
          also represented in this way. Every value that its computation
          allocates is immutable and has known fields, so Simplify lifts these
          allocations to static data. *)
  | Inlined_constant of
      { decl : Lcnf.decl;
        value : Lcnf.value
      }
      (** A closed term that is a literal, a constructor without fields or a
          function. Each use is replaced by that value. *)
  | Lazy_constant of
      { decl : Lcnf.decl;
        index : int;
        code_id : Code_id.t;
        function_slot : Function_slot.t;
        closure_symbol : Symbol.t
      }
      (** A closed term that is computed when first used. It is computed by the
          function described here, which takes one parameter of type [Void] and
          returns the value boxed. The value is then stored at [index] in the
          unit's array of such constants.

          A constant that depends on itself through a function is represented in
          the same way. Its unit uses it when the unit is initialised, at the
          point where Lean computes the constant. *)
  | Recomputed_constant of
      { decl : Lcnf.decl;
        code_id : Code_id.t;
        function_slot : Function_slot.t;
        closure_symbol : Symbol.t
      }
      (** A closed term that only applies cheap functions of the runtime, which
          have no effects, to literals. It is recomputed at each use by the
          function described here. That function takes one parameter of type
          [Void], returns the value unboxed and is always inlined, so that the
          optimiser sees the value of the term instead of a load. Lean marks
          closed terms as not to be inlined, but that only concerns Lean's own
          inliner. *)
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
      }  (** A C function of the program. *)
  | Missing_extern of
      { decl : Lcnf.decl;
        c_name : string
      }
      (** A function that the Lean runtime does not provide, in a unit that is
          compiled nevertheless. Calling the function fails. A unit of Lean's
          libraries is compiled in this way if the function belongs to Lean's
          runtime (see {!Lcnf_runtime.is_runtime_name}), since a program can
          import the unit without calling the function. Any unit is compiled in
          this way under [-lean-stub-missing-externs]. *)
  | Missing_declaration
      (** A declaration for which the exporter found no code. Calling it fails.
      *)
  | Unsupported_global of string

(** The globals of a unit, and the facts recorded so far during its translation.
*)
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

(** The representation of the values that Lean erases (types and proofs). This
    is a closure that takes one argument and returns itself. Lean code may apply
    such a value to any number of arguments, and expects the same value back.
    Calling this function causes the unit to define the closure. *)
val erased : t -> Simple.t

(** Whether a literal is a Flambda 2 constant or static data. Other literals are
    created by the runtime. *)
val is_static_literal : Lcnf.lit -> bool

(** The symbol of a string literal. The literal is then included in {!strings}.
*)
val string_symbol : t -> string -> Symbol.t

(** The string literals encountered so far, with their symbols. *)
val strings : t -> (string * Symbol.t) list

(** Records that the unit contains code that cannot be translated, for the given
    reason. *)
val record_unsupported : t -> string -> unit

(** The recorded reasons, in the order in which they were first recorded. *)
val unsupported : t -> string list

(** Records that the unit refers to the [Lean_runtime] module. *)
val record_runtime_use : t -> unit

(** Whether {!record_runtime_use} was called. *)
val runtime_used : t -> bool

(** Whether the unit has to define the closure of [erased]. *)
val erased_used : t -> bool

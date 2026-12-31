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

(** Information available throughout the translation of a unit: its declarations
    and those that it refers to. None of it changes during the translation. *)

(** The identifiers of a function that the unit defines. *)
type function_identifiers

(** The identifiers of a function, from their parts. *)
val create_function_identifiers :
  code_id:Code_id.t ->
  function_slot:Function_slot.t ->
  closure_symbol:Symbol.t ->
  function_identifiers

(** The code ID of the function. *)
val code_id : function_identifiers -> Code_id.t

(** The function slot of the function's closure. *)
val function_slot : function_identifiers -> Function_slot.t

(** The symbol of the function's closure. *)
val closure_symbol : function_identifiers -> Symbol.t

(** A declaration that the code of the unit's file names, classified by what
    defines it and by how its uses are compiled. *)
type global = private
  | Function of
      { decl : Lcnf.decl;
        ids : function_identifiers
      }  (** A function that the unit defines from the code of the file. *)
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
        ids : function_identifiers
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
        ids : function_identifiers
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
      }
      (** A C function of the program: any external function that is not a
          function of Lean's runtime (see [Missing_extern]). *)
  | Missing_extern of
      { decl : Lcnf.decl;
        c_name : string;
        reported : bool
      }
      (** A function of Lean's runtime that the OxCaml runtime does not provide,
          in a unit that is compiled nevertheless. A function of Lean's runtime
          is one that a module of Lean's own libraries declares, or one whose
          name is recognised by {!Lcnf_runtime.is_runtime_name}. Calling the
          function fails. A unit of Lean's libraries is compiled in this way,
          since a program can import the unit without calling the function. Any
          unit is compiled in this way under [-lean-stub-missing-externs].

          [reported] is whether each declaration that uses the function is
          reported as unsupported, for the reason {!missing_primitive}. It is
          false in a unit of Lean's libraries, and true in any other unit, which
          is rejected for that reason without the option. *)
  | Missing_declaration
      (** A declaration for which the exporter found no code. Calling it fails.
      *)
  | Unsupported_global of string
      (** A declaration that cannot be compiled. The string is the reason,
          worded to follow the name of the declaration. *)

(** The reason for which a declaration is unsupported when it is the function of
    Lean's runtime with the given name, and the OxCaml runtime does not provide
    that function. As the reason of [Unsupported_global], it is worded to follow
    the name of the declaration. *)
val missing_primitive : string -> string

(** The globals of a unit. *)
type t

(** Classifies the declarations of a unit's file. [imported_unit] returns the
    compilation unit of the given name, which the unit imports.
    [stub_missing_externs] is the value of [-lean-stub-missing-externs].
    [library_unit] is whether the unit is a unit of Lean's libraries. *)
val create :
  machine_width:Target_system.Machine_width.t ->
  compilation_unit:Compilation_unit.t ->
  runtime:Lcnf_runtime.lookup ->
  imported_unit:(string -> Compilation_unit.t) ->
  stub_missing_externs:bool ->
  library_unit:bool ->
  Lcnf.t ->
  t

(** The target's word size. *)
val machine_width : t -> Target_system.Machine_width.t

(** The unit being compiled. *)
val compilation_unit : t -> Compilation_unit.t

(** The positions of the values of the runtime. *)
val runtime : t -> Lcnf_runtime.lookup

(** Whether [-lean-stub-missing-externs] is given. *)
val stub_missing_externs : t -> bool

(** The globals of the unit, by name of declaration. *)
val globals : t -> global Lcnf.Name.Map.t

(** The other units that define declarations of the unit's file. *)
val imported_units : t -> Compilation_unit.Set.t

(** The number of [Lazy_constant] globals. *)
val lazy_count : t -> int

(** The declarations of the unit, in the order they are defined. *)
val components : t -> Lcnf_dependencies.component list

(** The global of a declaration that the code of the unit's file names. *)
val find_global : t -> Lcnf.Name.t -> global

(** The declaration of a global, if the unit's file has it and the global is
    supported. *)
val decl : global -> Lcnf.decl option

(** The global of a declaration of the unit's file. *)
val global_of_decl : t -> Lcnf.decl -> global

(** The location of a declaration, in a scope named after it, so that backtraces
    and inlined frames name the Lean declaration. *)
val decl_debuginfo : t -> Lcnf.decl -> Debuginfo.t

(** An integer of the target. *)
val target_int : t -> int -> Target_ocaml_int.t

(** The tagged immediate of an integer. *)
val tagged_int : t -> int -> Simple.t

(** Whether a literal is a Flambda 2 constant or static data. Other literals are
    created by the runtime. *)
val is_static_literal : Lcnf.lit -> bool

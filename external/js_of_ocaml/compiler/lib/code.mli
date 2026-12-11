(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2010 Jérôme Vouillon
 * Laboratoire PPS - CNRS Université Paris Diderot
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)
open! Stdlib

module Addr : sig
  type t = int

  val to_string : t -> string

  val zero : t

  val succ : t -> t

  val pred : t -> t

  module Set = Int_set
  module Map = Int_trie

  module Hashtbl : Hashtbl.S with type key = t
end

(** The Flambda kind of a variable of the OxCaml JSIR backend, which
    determines its representation in WebAssembly. [Tagged_immediate] is the
    subkind of [Value]: such a variable is known to hold an integer. *)
module Kind : sig
  type t =
    | Value
    | Tagged_immediate
    | Naked_immediate
    | Naked_int8
    | Naked_int16
    | Naked_int32
    | Naked_int64
    | Naked_nativeint
    | Naked_float32
    | Naked_float

  val to_string : t -> string

  val print : Format.formatter -> t -> unit

  val equal : t -> t -> bool

  val is_value : t -> bool
  (** [true] for [Value] and [Tagged_immediate]. *)
end

module Var : sig
  type t [@@ocaml.immediate]

  val print : Format.formatter -> t -> unit

  val equal : t -> t -> bool

  val idx : t -> int

  val of_idx : int -> t

  val fresh : unit -> t

  val fresh_n : string -> t

  val fork : t -> t

  val count : unit -> int

  val compare : t -> t -> int

  val get_name : t -> string option

  val set_name : t -> ?generated:bool -> string -> unit

  val generated_name : t -> bool

  val propagate_name : t -> t -> unit

  val forget_generated_name : t -> unit

  val get_kind : t -> Kind.t option
  (** The Flambda kind recorded for a variable by the OxCaml JSIR backend.
      Like names, kinds are kept in mutable state and are inherited by
      {!fork}. Variables without a kind are created by [js_of_ocaml] passes or
      are intermediate results of the JSIR translation. *)

  val set_kind : t -> Kind.t -> unit

  val print_with_kind : Format.formatter -> t -> unit
  (** Like {!print}, followed by the kind of the variable if it is not
      [Value]. *)

  val reset : unit -> unit

  val set_last : int -> unit
  (** [set_last n] ensures that subsequent calls to [fresh] return indices
      greater than [n]. *)

  val last : unit -> t
  (** The last allocated variable. *)

  module Set : Int_set.S with type elt = t

  module Map : Map.S with type key = t

  module Hashtbl : Hashtbl.S with type key = t

  module Tbl : sig
    type key = t

    type 'a t

    type size = unit

    val get : 'a t -> key -> 'a

    val set : 'a t -> key -> 'a -> unit

    val length : 'a t -> int

    val make : size -> 'a -> 'a t

    val iter : (key -> 'a -> unit) -> 'a t -> unit
  end

  module ISet : sig
    type elt = t

    type t

    val empty : unit -> t

    val iter : (elt -> unit) -> t -> unit

    val mem : t -> elt -> bool

    val add : t -> elt -> unit

    val remove : t -> elt -> unit

    val copy : t -> t
  end
end

type cont = Addr.t * Var.t list

type prim =
  | Vectlength of Optimization_hint.array_kind
  | Array_get
  | Extern of string * Optimization_hint.ccall option
  | Not
  | IsInt
  | Eq
  | Neq
  | Lt
  | Le
  | Ult

type array_or_not =
  | Array
  | NotArray
  | Unknown

module Native_string : sig
  type t = private
    | Byte of string
    | Utf of Utf8_string.t

  val of_string : string -> t

  val of_bytestring : string -> t

  val equal : t -> t -> bool
end

type constant =
  | String of string
  | NativeString of Native_string.t
  | Float of Int64.t
  | Float32 of Int64.t
  | Float_array of Int64.t array
  | Int of Targetint.t
  | Int32 of Int32.t  (** Only produced when compiling to WebAssembly. *)
  | Int64 of Int64.t
  | NativeInt of Targetnativeint.t
  | Tuple of int * constant array * array_or_not
  | Null_

module Constant : sig
  type t = constant

  val ocaml_equal : t -> t -> bool option
  (** Guaranteed equality in terms of OCaml [(=)]: if [constant_equal a b =
    Some v], then [Poly.equal a b = v]. This is used for optimization purposes. *)
end

type loc =
  | No
  | Before of Addr.t
  | After of Addr.t

val noloc : loc

val location_of_pc : int -> loc

type prim_arg =
  | Pv of Var.t
  | Pc of constant

type special = Alias_prim of string

type mutability =
  | Immutable
  | Maybe_mutable

type field_type =
  | Non_float
  | Float

type yielding_kind =
  | Unyielding
  | May_yield
  | Unknown

type function_slot =
  { offset : int
  ; arity : int
  }

type expr =
  | Apply of
      { f : Var.t
      ; args : Var.t list
      ; exact : bool (* if true, then # of arguments = # of parameters *)
      ; yielding : yielding_kind
        (* if [Unyielding], the OCaml compiler has proven that this call cannot
           perform an effect that would capture the current continuation
           (see [Instruct.Event_unyielding_call]). It is thus safe to call
           the direct-style version of the function even in CPS context.
           [May_yield] is always a sound default. The flag applies only to this
           call; it says nothing about the call's result (which may be a
           closure that yields when later applied).
           [Unknown] is used for calls emitted by passes that run after
           [Partial_cps_analysis], which fails if it encounters [Unknown]. *)
      }
  | Block of int * Var.t array * array_or_not * mutability
  | Field of Var.t * int * field_type
  | Closure of
      Var.t list * cont * (Optimization_hint.closure_hint option * Parse_info.t option)
  | Constant of constant
  | Prim of prim * prim_arg list
  | Special of special
  (* Explicit representation of Flambda closures, emitted by the OxCaml JSIR
     backend for wasm_of_ocaml instead of [Closure]. *)
  | Code of
      { params : Var.t list
      ; cont : cont
      ; hint : Optimization_hint.closure_hint option
      ; loc : Parse_info.t option
      ; export : string option
      ; param_kinds : Kind.t list
      ; result_kind : Kind.t
      }
      (** A closed function, bound only in toplevel code. Its bound variable is
          a code variable, not a value: it may only appear as a function
          slot's code in [Set_of_closures] or as [code] in [Apply_code], and
          may be referenced anywhere in the program, including before its
          binding. [params] is non-empty; its last element is the closure
          parameter, so the arity is [List.length params - 1]. Free variables
          of the body must be bound in toplevel code or be code variables. When
          [export = Some name], other compilation units may reference this code
          via [External_code { name; _ }]. [param_kinds] are the Flambda kinds
          of the parameters other than the closure, and [result_kind] the kind
          of the result: they are the calling convention of the code for
          [Apply_code]. Closures of the code are always called with the
          uniform calling convention, where all arguments and the result are
          values (numbers are boxed and immediates tagged). *)
  | External_code of
      { name : string
      ; param_kinds : Kind.t list
      ; result_kind : Kind.t
      }
      (** External code exported by another compilation unit as [name], whose
          [param_kinds] and [result_kind] must be those of the exported
          [Code]. Its bound variable is a code variable (see [Code]). *)
  | Set_of_closures of
      { function_slots : (function_slot * Var.t) list
      ; value_slots : (int * Var.t) list
      }
      (** Allocate a set of closures from non-empty [function_slots] (each
          paired with its code variable, whose arity must match the slot's) and
          [value_slots] (each paired with its offset). Evaluates to the closure
          of the first function slot. All slot offsets must be distinct and
          non-negative. *)
  | Project_function_slot of
      { closure : Var.t
      ; move_from : function_slot
      ; move_to : function_slot
      }
      (** Given [closure] for slot [move_from] in a set of closures, evaluates
          to the closure for slot [move_to] in the same set. *)
  | Project_value_slot of
      { closure : Var.t
      ; project_from : function_slot
      ; value_slot : int
      }
      (** Given [closure] for slot [project_from] in a set of closures,
          evaluates to the value slot at non-negative offset [value_slot] in
          the same set. *)
  | Apply_code of
      { code : Var.t
      ; closure : Var.t option
      ; args : Var.t list
      }
      (** Direct call to code variable [code] with [List.length args] equal to
          its arity. When [closure] is [Some c], [c] is passed as the closure
          parameter; [None] is valid only when the code does not use its
          closure parameter. *)

(** The function defined by a [Closure] or [Code] expression. *)
type function_ =
  { params : Var.t list
  ; cont : cont  (** Entry continuation. *)
  ; loc : Parse_info.t option
  }

val function_of_expr : expr -> function_ option
(** [None] for expressions other than [Closure] and [Code]. *)

val is_flambda_closure_expr : expr -> bool
(** [true] for [Code], [External_code], [Set_of_closures],
    [Project_function_slot], [Project_value_slot], and [Apply_code]. *)

(** The primitives that the OxCaml JSIR backend emits for the Flambda
    primitives [Box_number], [Unbox_number], [Tag_immediate] and
    [Untag_immediate]. They take one argument and are identities in
    JavaScript, where numbers are neither boxed nor tagged. *)
module Number_conversion : sig
  type number =
    | Float
    | Float32
    | Int32
    | Int64
    | Nativeint

  type t =
    | Box of number
    | Unbox of number
    | Tag_immediate
    | Untag_immediate

  val all : t list

  val prim_name : t -> string

  val of_prim_name : string -> t option

  val prim : t -> prim
end

val flambda_closures_not_supported : unit -> 'a

type instr =
  | Let of Var.t * expr
  | Assign of Var.t * Var.t
  | Set_field of Var.t * int * field_type * Var.t
  | Offset_ref of Var.t * int
  | Array_set of Var.t * Var.t * Var.t
  | Event of Parse_info.t

type last =
  | Return of Var.t
  | Raise of Var.t * [ `Normal | `Notrace | `Reraise ]
  | Stop
  | Branch of cont
  | Cond of Var.t * cont * cont
  | Switch of Var.t * cont array
  | Pushtrap of cont * Var.t * cont
  | Poptrap of cont

type block =
  { params : Var.t list
  ; body : instr list
  ; branch : last
  }

type program =
  { start : Addr.t
  ; blocks : block Addr.Map.t
  ; free_pc : Addr.t
  }

(** A [program] in a form that can be marshaled. *)
module Marshalable_program : sig
  type t

  val of_program : program -> t

  val to_program : t -> program
end

(** The target a JSIR file (.cm-jsir-js or .cm-jsir-wasm) was produced for. *)
type jsir_target =
  | Js
  | Wasm

(** The linkage name of a symbol of the OxCaml JSIR backend, which identifies
    it across compilation units. *)
module Linkage_name : sig
  type t

  val of_string : string -> t

  val to_string : t -> string

  module Hashtbl : Hashtbl.S with type key = t
end

module Variable_name : sig
  type t

  val of_var : Var.t -> t option

  val set : Var.t -> t -> unit
end

type jsir_file =
  { target : jsir_target
  ; program : Marshalable_program.t
  ; last_var : int
        (** Highest variable index used in [program]. [Var] keeps this in mutable
            state, so the OxCaml JSIR backend must communicate it to
            [js_of_ocaml] to keep the two in sync. *)
  ; var_names : (Var.t * Variable_name.t) list
        (** The names of the variables of [program]. [Var] keeps these in
            mutable state too, so the OxCaml JSIR backend must communicate them
            to [js_of_ocaml]. *)
  ; var_kinds : (Var.t * Kind.t) list
        (** The Flambda kinds of the variables of [program] (see
            {!Var.get_kind}), which [Var] also keeps in mutable state. *)
  ; imported_compilation_units : string list
        (** Full paths of the compilation units that must be linked, and
            initialised, before [program]: those whose symbols it fetches from
            the global symbol table, and those the OCaml source refers to.
            Needed to fill in [Unit_info.t]. *)
  ; exported_compilation_unit : string
        (** Full path of the compilation unit [program] defines. Needed to fill
            in [Unit_info.t]. *)
  ; force_link : bool
        (** Whether the unit was compiled with [-linkall], so must be linked
            even if nothing requires it. Needed to fill in [Unit_info.t]. *)
  ; whole_program : bool
        (** Whether [program] is a whole program, which the OxCaml JSIR linker
            makes from the units of an executable, rather than a compilation
            unit. *)
  ; symbol_imports : (Var.t * Linkage_name.t) list
        (** The variables bound at the start of the entry block of [program]
            to the symbols of other compilation units. Used by the OxCaml JSIR
            linker, which replaces them with the exporting unit's variables. *)
  ; symbol_exports : (Linkage_name.t * Var.t) list
        (** The symbols of this unit that other compilation units may fetch,
            with the variables holding their values. Used by the OxCaml JSIR
            linker. *)
  }
(** Contents of a JSIR file (.cm-jsir-js or .cm-jsir-wasm) produced by the OxCaml JSIR backend
    (after the magic number), marshaled. *)

module Print : sig
  type xinstr =
    | Instr of instr
    | Last of last

  val expr : Format.formatter -> expr -> unit

  val constant : Format.formatter -> constant -> unit

  val var_list : Format.formatter -> Var.t list -> unit

  val instr : Format.formatter -> instr -> unit

  val block : Format.formatter -> (Addr.t -> xinstr -> string) -> int -> block -> unit

  val program : Format.formatter -> (Addr.t -> xinstr -> string) -> program -> unit

  val last : Format.formatter -> last -> unit

  val cont : Format.formatter -> cont -> unit
end

type 'c fold_blocs = block Addr.Map.t -> Addr.t -> (Addr.t -> 'c -> 'c) -> 'c -> 'c

type fold_blocs_poly = { fold : 'a. 'a fold_blocs } [@@unboxed]

val fold_closures :
     program
  -> (Var.t option -> Var.t list -> cont -> Parse_info.t option -> 'd -> 'd)
  -> 'd
  -> 'd
(** [fold_closures p f init] folds [f] over all closures in the program [p],
    starting from the initial value [init]. For each closure, [f] is called
    with the following arguments: the closure name (enclosed in
    {!Stdlib.Some}), its parameter list, the address and parameter instantiation
    of its first block, the optional closure location and the current accumulator.
    In addition, [f] is called on the initial block [p.start], with
    [None] as the closure name.  All closures in all blocks of [p] are
    included in the fold, not only the ones reachable from
    [p.start]. *)

val fold_closures_innermost_first :
     program
  -> (Var.t option -> Var.t list -> cont -> Parse_info.t option -> 'd -> 'd)
  -> 'd
  -> 'd
(** Similar to {!fold_closures}, but applies the fold function to the
    innermost closures first. Unlike with {!fold_closures}, only the closures
    reachable from [p.start] are considered. *)

val fold_closures_outermost_first :
     program
  -> (Var.t option -> Var.t list -> cont -> Parse_info.t option -> 'd -> 'd)
  -> 'd
  -> 'd
(** Similar to {!fold_closures}, but applies the fold function to the
    outermost closures first. Unlike with {!fold_closures}, only the closures
    reachable from [p.start] are considered. *)

val fold_children : 'c fold_blocs

val fold_children_skip_try_body : 'c fold_blocs

val poptraps : block Addr.Map.t -> Addr.t -> Addr.Set.t

val return_values : program -> Var.Set.t Var.Map.t

val traverse :
  fold_blocs_poly -> (Addr.t -> 'c -> 'c) -> Addr.t -> block Addr.Map.t -> 'c -> 'c

val preorder_traverse :
  fold_blocs_poly -> (Addr.t -> 'c -> 'c) -> Addr.t -> block Addr.Map.t -> 'c -> 'c

val last_instr : instr list -> instr option
(** Last instruction of a block body, ignoring events *)

val used_blocks : program -> BitSet.t

val prepend : program -> instr list -> program

val empty : program

val compact : program -> program

val is_empty : program -> bool

val uses_flambda_closures : program -> bool
(** Whether any block in the program contains an expression satisfying
    {!is_flambda_closure_expr}. *)

val equal : program -> program -> bool

val print_diff : program -> program -> unit

val check_updates : name:string -> program -> program -> updates:int -> unit

val invariant : program -> unit

val cont_equal : cont -> cont -> bool

val cont_compare : cont -> cont -> int

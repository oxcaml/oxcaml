(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Basic operations on core types *)

open Asttypes
open Types

(**** Sets, maps and hashtables of types ****)

module TypeSet : sig
  include Set.S with type elt = transient_expr
  val add: type_expr -> t -> t
  val mem: type_expr -> t -> bool
  val singleton: type_expr -> t
  val exists: (type_expr -> bool) -> t -> bool
  val elements: t -> type_expr list
  val debug_print : Format.formatter -> t -> unit
end
module TransientTypeMap : Map.S with type key = transient_expr
module TypeMap : sig
  include Map.S with type key = transient_expr
                     and type 'a t = 'a TransientTypeMap.t
  val add: type_expr -> 'a -> 'a t -> 'a t
  val find: type_expr -> 'a t -> 'a
  val singleton: type_expr -> 'a -> 'a t
  val fold: (type_expr -> 'a -> 'b -> 'b) -> 'a t -> 'b -> 'b
end
module TypeHash : sig
  include Hashtbl.S with type key = transient_expr
  val mem: 'a t -> type_expr -> bool
  val add: 'a t -> type_expr -> 'a -> unit
  val replace: 'a t -> type_expr -> 'a -> unit
  val remove: 'a t -> type_expr -> unit
  val find: 'a t -> type_expr -> 'a
  val find_opt: 'a t -> type_expr -> 'a option
  val iter: (type_expr -> 'a -> unit) -> 'a t -> unit
end
module TypePairs : sig
  type t
  val create: int -> t
  val clear: t -> unit
  val add: t -> type_expr * type_expr -> unit
  val mem: t -> type_expr * type_expr -> bool
  val iter: (type_expr * type_expr -> unit) -> t -> unit
end

(**** Levels ****)

val generic_level: int
        (* level of polymorphic variables; = Ident.highest_scope *)
val subject_level: int
        (* level of the subject of moregen; = generic_level - 1*)
val lowest_level: int
        (* lowest level for type nodes; = Ident.lowest_scope *)

(** A pool holds the type, sort and mode variables and [Tivar]s to process
    (sweep) when leaving a generalization point (see
    [Ctype.with_local_level_gen]). Pools form a tree, whose current path is the
    stack of pools. *)
type pool

(** [with_new_pool ~level ~exit f] runs [f] in a new pool at [level], a child
    of the current pool. Once [f] returns, the pool is swept: [exit pool]
    processes its contents (see {!take_pool_contents}), in the pool, which is
    then closed.

    The pool may be added to after it is closed (see {!with_pool}). It is then
    swept again automatically, once no {!with_pool} is running. *)
val with_new_pool : level:int -> exit:(pool -> unit) -> (unit -> 'a) -> 'a

val pool_level : pool -> int

type pool_contents =
  { types : transient_expr list;
    sorts : Jkind_types.Sort.t list;
    tivars : transient_expr list;
    modes : Mode.packed_var list
  }

(** Empties a pool, returning its contents since it was created or last swept:
    the types, sorts and modes at its level and above, and the [Tivar]s added by
    {!add_to_ivar_pool}. *)
val take_pool_contents : pool -> pool_contents

val add_to_pool: level:int -> transient_expr -> unit
        (* Add a type node to the pool associated to the level (which should
           be the level of the type node).
           Do nothing if [level = generic_level] or [level = lowest_level]. *)
val add_to_sort_pool: level:int -> Jkind_types.Sort.t -> unit
        (* Like [add_to_pool], but adds a sort to the pool. *)

(** Add a mode variable at [level] to the pool for [level]. Do nothing if
    [level = generic_level] or [level = lowest_level]. *)
val add_to_mode_pool : level:int -> Mode.packed_var -> unit

(** Add a [Tivar] waited on at [level] to the pool for [level]. *)
val add_to_ivar_pool : level:int -> transient_expr -> unit

(** Whether [with_new_pool] is running, i.e. some pool other than the initial
    one is open. *)
val in_generalization_scope : unit -> bool

(** Iterate over the [Tivar]s of the pool for [level] (see
    {!add_to_ivar_pool}). Some may have been lowered, or linked. *)
val iter_ivar_pool : level:int -> (transient_expr -> unit) -> unit

(** Empty the [Tivar]s of the pool for [level], returning them. *)
val take_ivar_pool : level:int -> transient_expr list

(** The current pool, which may be closed. *)
val current_pool : unit -> pool

(** [with_pool pool f] runs [f] in [pool] (e.g. a suspended constraint, in the
    pool it was created in), on the path from [pool] to the initial pool, which
    may be closed. Once [f] returns or raises, if no other [with_pool] is
    running, the closed pools added to since they were swept (on any branch) are
    swept again, innermost first. *)
val with_pool : pool -> (unit -> 'a) -> 'a

val newty3: level:int -> scope:int -> type_desc -> type_expr
        (* Create a type with a fresh id *)
val newty2: level:int -> type_desc -> type_expr
        (* Create a type with a fresh id and no scope *)

val newgenty: type_desc -> type_expr
        (* Create a generic type *)
val newgenvar: ?name:string -> jkind_lr -> type_expr
        (* Return a fresh generic variable *)
val newgenstub: scope:int -> jkind_lr -> type_expr
        (* Return a fresh generic node, to be instantiated
           by [Transient_expr.set_stub_desc] *)

val new_quote_ty: type_expr -> type_expr
        (* Quote a type expression *)
val new_splice_ty: type_expr -> type_expr
        (* Splice a type expression *)
val new_quote_eval_ty: type_expr -> type_expr
        (* Quote-eval a type expression *)
val new_box_ty: type_expr -> type_expr
        (* Box a type expression *)

val new_sort_var: level:int -> Jkind_types.Sort.var

(**** Types ****)

val is_Tunivar: type_expr -> bool
val is_Tconstr: type_expr -> bool
val is_Tpoly: type_expr -> bool
val is_poly_Tpoly: type_expr -> bool
val dummy_method: label
val type_kind_is_abstract: type_declaration -> bool
val type_origin: type_declaration -> type_origin

(** [is_param_Tvar p] returns true when the type parameter [p] is a [Tvar]. *)
val is_param_Tvar : type_expr -> bool

(**** polymorphic variants ****)

val is_fixed: row_desc -> bool
(* Return whether the row is directly marked as fixed or not *)

val has_fixed_explanation: row_desc -> bool
(* Return whether the row should be treated as fixed or not.
   In particular, [is_fixed row] implies [has_fixed_explanation row].
*)

val fixed_explanation: row_desc -> fixed_explanation option
(* Return the potential explanation for the fixed row *)

val merge_fixed_explanation:
  fixed_explanation option -> fixed_explanation option
  -> fixed_explanation option
(* Merge two explanations for a fixed row *)

val static_row: row_desc -> bool
        (* Return whether the row is static or not *)
val tvariant_not_immediate: row_desc -> bool
        (* Return whether the polymorphic variant is non-immediate
           (i.e., has arguments or is open) *)
val hash_variant: label -> int
        (* Hash function for variant tags *)

val proxy: type_expr -> type_expr
        (* Return the proxy representative of the type: either itself
           or a row variable *)

(** [is_row_Tvar ty] returns true when the row type [ty] is a [Tvar].*)
val is_row_Tvar : type_expr -> bool

(* Poly types. *)

(* These three functions can only be called on [Tpoly] nodes. *)
val tpoly_is_mono : type_expr -> bool
val tpoly_get_mono : type_expr -> type_expr
val tpoly_get_poly : type_expr -> type_expr * type_expr list

(* Create an expression for the unboxing of the given type
   if one exists in an empty environment *)
val simple_unbox_ty : type_expr -> type_expr option

(**** Utilities for private abbreviations with fixed rows ****)
val row_of_type: type_expr -> type_expr
val has_constr_row: type_expr -> bool
val is_row_name: string -> bool
val is_constr_row: allow_ident:bool -> type_expr -> bool

(* Set the polymorphic variant row_name field *)
val set_static_row_name: type_declaration -> Path.t -> unit

(**** Utilities for type traversal ****)

val iter_type_expr:
  (type_expr -> unit) -> (Mode.With_locality.lr -> unit) ->
  type_expr -> unit
        (* Iteration on types *)
val fold_type_expr:
  ('a -> type_expr -> 'a) -> ('a -> Mode.With_locality.lr -> 'a) ->
  'a -> type_expr -> 'a
val iter_row: (type_expr -> unit) -> row_desc -> unit
        (* Iteration on types in a row *)
val fold_row: ('a -> type_expr -> 'a) -> 'a -> row_desc -> 'a
val iter_abbrev: (type_expr -> unit) -> abbrev_memo -> unit
        (* Iteration on types in an abbreviation list *)
val iter_type_expr_kind: (type_expr -> unit) ->
  (type_decl_kind -> unit)

val iter_type_expr_cstr_args: (type_expr -> unit) ->
  (constructor_arguments -> unit)
val map_type_expr_cstr_args: (type_expr -> type_expr) ->
  (constructor_arguments -> constructor_arguments)

(**** Utilities for type marking ****)

val mark_type: type_mark -> type_expr -> unit
        (* Mark a type recursively *)
val mark_type_params: type_mark -> type_expr -> unit
        (* Mark the sons of a type node recursively *)

(**** (Object-oriented) iterator ****)

type 'a type_iterators =
  { it_signature: 'a type_iterators -> signature -> unit;
    it_signature_item: 'a type_iterators -> signature_item -> unit;
    it_value_description: 'a type_iterators -> value_description -> unit;
    it_type_declaration: 'a type_iterators -> type_declaration -> unit;
    it_extension_constructor:
        'a type_iterators -> extension_constructor -> unit;
    it_module_declaration: 'a type_iterators -> module_declaration -> unit;
    it_modtype_declaration: 'a type_iterators -> modtype_declaration -> unit;
    it_class_declaration: 'a type_iterators -> class_declaration -> unit;
    it_class_type_declaration:
        'a type_iterators -> class_type_declaration -> unit;
    it_jkind_declaration: 'a type_iterators -> jkind_declaration -> unit;
    it_functor_param: 'a type_iterators -> functor_parameter -> unit;
    it_module_type: 'a type_iterators -> module_type -> unit;
    it_class_type: 'a type_iterators -> class_type -> unit;
    it_type_kind: 'a type_iterators -> type_decl_kind -> unit;
    it_do_type_expr: 'a type_iterators -> 'a;
    it_type_expr: 'a type_iterators -> type_expr -> unit;
    it_mode_expr: Mode.With_locality.lr -> unit;
    it_modality: Mode.Modality.t -> unit;
    it_path: Path.t -> unit; }

type type_iterators_full = (type_expr -> unit) type_iterators
type type_iterators_without_type_expr = (unit -> unit) type_iterators

val type_iterators: type_mark -> type_iterators_full
        (* Iteration on arbitrary type information, including [type_expr].
           [it_type_expr] calls [mark_node] to avoid loops. *)

val type_iterators_without_type_expr: type_iterators_without_type_expr
        (* Iteration on arbitrary type information.
           Cannot recurse on [type_expr]. *)

(**** Utilities for copying ****)

val copy_type_desc:
    ?keep_names:bool -> (type_expr -> type_expr) ->
    (Mode.With_locality.lr -> Mode.With_locality.lr) -> type_desc -> type_desc
        (* Copy on types *)
val copy_row:
    (type_expr -> type_expr) ->
    bool -> row_desc -> bool -> type_expr -> row_desc

val copy_commu : commutable -> commutable

module For_copy : sig

  type copy_scope
        (* The private state that the primitives below are mutating, it should
           remain scoped within a single [with_scope] call.

           While it is possible to circumvent that discipline in various
           ways, you should NOT do that. *)

  val redirect_desc: copy_scope -> type_expr -> type_desc -> unit
        (* Temporarily change a type description *)

  val mode_instantiate :
    copy_scope -> current_level:int ->
    Mode.With_locality.lr -> Mode.With_locality.lr
        (* Instantiates a generic mode variable to level [current_level] *)

  val mode_copy_generic :
    copy_scope -> Mode.With_locality.lr -> Mode.With_locality.lr
        (* Copies the generic parts of a mode variable
           without changing its level *)

  val mode_copy_for_saving :
    copy_scope -> Mode.With_locality.lr -> Mode.With_locality.lr
        (* Deeply copies a mode variable without changing its level, giving
           the copies negative (persistent) ids, for storing in a cmi file. *)

  val mode_copy_for_restoring :
    copy_scope -> Mode.With_locality.lr -> Mode.With_locality.lr
        (* Deeply copies a mode variable without changing its level.
           Asserts that the original has negative ids. *)

  val with_scope: (copy_scope -> 'a) -> 'a
        (* [with_scope f] calls [f] and restores saved type descriptions
           before returning its result. *)
end

(**** Memorization of abbreviation expansion ****)

val find_expans: private_flag -> Path.t -> abbrev_memo -> type_expr option
        (* Look up a memorized abbreviation *)
val cleanup_abbrev: unit -> unit
        (* Flush the cache of abbreviation expansions.
           When some types are saved (using [output_value]), this
           function MUST be called just before. *)
val memorize_abbrev:
        abbrev_memo ref ->
        private_flag -> Path.t -> type_expr -> type_expr -> unit
        (* Add an expansion in the cache *)
val forget_abbrev:
        abbrev_memo ref -> Path.t -> unit
        (* Remove an abbreviation from the cache *)

(**** Backtracking ****)

val snapshot: unit -> snapshot
val backtrack: snapshot -> unit
        (* Backtrack to a given snapshot. Only possible if you have
           not already backtracked to a previous snapshot.
           Calls [cleanup_abbrev] internally *)

(**** Utilities for labels ****)

val is_optional_parsetree : Parsetree.arg_label -> bool
val is_optional : arg_label -> bool
val is_position : arg_label -> bool
val is_omittable : arg_label -> bool
val label_name : arg_label -> label

(* Returns the label name with first character '?' or '~' as appropriate. *)
val prefixed_label_name : arg_label -> label

val extract_label :
    label -> (arg_label * 'a) list ->
    (arg_label * 'a * bool * (arg_label * 'a) list) option
(* actual label,
   value,
   whether (label, value) was at the head of the list,
   list without the extracted (label, value) *)

(**** Utilities for class types ****)

(* Get the class signature within a class type *)
val signature_of_class_type : class_type -> class_signature

(* Get the body of a class type (i.e. without parameters) *)
val class_body : class_type -> class_type

(* Fully expand the head of a class type *)
val scrape_class_type : class_type -> class_type

(* Return the number of parameters of a class type *)
val class_type_arity : class_type -> int

(* Given a path and type parameters, add an abbreviation to a class type *)
val abbreviate_class_type :
  Path.t -> type_expr list -> class_type -> class_type

(* Get the self type of a class *)
val self_type : class_type -> type_expr

(* Get the row variable of the self type of a class *)
val self_type_row : class_type -> type_expr

(* Return the methods of a class signature *)
val methods : class_signature -> string list

(* Return the virtual methods of a class signature *)
val virtual_methods : class_signature -> string list

(* Return the concrete methods of a class signature *)
val concrete_methods : class_signature -> MethSet.t

(* Return the public methods of a class signature *)
val public_methods : class_signature -> string list

(* Return the instance variables of a class signature *)
val instance_vars : class_signature -> string list

(* Return the virtual instance variables of a class signature *)
val virtual_instance_vars : class_signature -> string list

(* Return the concrete instance variables of a class signature *)
val concrete_instance_vars : class_signature -> VarSet.t

(* Return the type of a method.
   @raises [Assert_failure] if the class has no such method. *)
val method_type : label -> class_signature -> type_expr

(* Return the type of an instance variable.
   @raises [Assert_failure] if the class has no such method. *)
val instance_variable_type : label -> class_signature -> type_expr

(**** Forward declarations ****)
val print_raw: (Format.formatter -> type_expr -> unit) ref

(* These modules exists here to resolve a dependency cycle: [Subst], [Predef],
   [Datarepr], and [Env] must not depend on [Jkind].  The portions intended for
   use outside of those modules are re-exported as [Jkind.With_bounds] and
   documented in [jkind.mli]. *)
module Jkind0 : sig
  open Allowance

  module Mod_bounds : sig
    module Crossing = Mode.Crossing
    module Externality = Jkind_axis.Externality

    type t = mod_bounds =
      { crossing : Mode.Crossing.t;
        externality: Jkind_axis.Externality.t;
      }

    val create : Crossing.t -> externality:Externality.t -> t

    val crossing : t -> Crossing.t
    val externality : t -> Externality.t

    val set_crossing : Crossing.t -> t -> t
    val set_externality : Externality.t -> t -> t

    (** [set_min_in_set bounds axes] sets all the axes in [axes] to their [min]
        within [bounds] *)
    val set_min_in_set : t -> Jkind_axis.Axis_set.t -> t

    val is_max : t -> bool

    val min : t
    val max : t
    val for_arrow : t

    val equal : t -> t -> bool
    val join : t -> t -> t
    val to_axis_lattice : t -> Axis_lattice.t
    val of_axis_lattice : Axis_lattice.t -> t
    val meet : t -> t -> t

    val mask_of_modality : modality:Mode.Modality.Const.t -> Axis_lattice.t

    (** [apply_mask bounds mask] takes the meet of [bounds] and [mask]. *)
    val apply_mask : t -> Axis_lattice.t -> t

    val debug_print : Format.formatter -> t -> unit
  end

  module With_bounds : sig
    type 'd t = 'd with_bounds constraint 'd = 'l * 'r

    include Allow_disallow with type (_, _, 'd) sided = 'd t

    val add_modality :
      modality:Mode.Modality.Const.t ->
      type_expr:type_expr ->
      (allowed * disallowed) t ->
      (allowed * disallowed) t

    val add_bound :
      type_expr -> With_bounds_type_info.t -> with_bounds_types ->
      with_bounds_types

    val map_type_expr :
      (type_expr -> type_expr) -> ('l * 'r) with_bounds -> ('l * 'r) with_bounds

    val is_empty : ('l * 'r) with_bounds -> bool
  end

  module Base_and_axes : sig
    include Allowance.Allow_disallow
      with type (_, 'layout, 'd) sided = ('layout, 'd) base_and_axes

    val map_layout :
      ('a -> 'b) -> ('a, 'd) base_and_axes -> ('b, 'd) base_and_axes

    val map_layout_option :
      ('a -> 'b option) -> ('a, 'd) base_and_axes ->
      ('b, 'd) base_and_axes option

    val meet_scannable_axes :
      Jkind_types.Layout.Const.t jkind_base ->
      Jkind_types.Scannable_axes.t ->
      Jkind_types.Layout.Const.t jkind_base

    val apply_operator :
      Jkind_types.Layout.Const.t jkind_base ->
      Jkind_types.Kind_operator.t ->
      Jkind_types.Layout.Const.t jkind_base

    val try_allow_l :
      ('layout, 'l * 'r) base_and_axes ->
      ('layout, allowed * 'r) base_and_axes option

    val try_allow_r :
      ('layout, 'l * 'r) base_and_axes ->
      ('layout, 'l * allowed) base_and_axes option
  end

  module Const : sig
    type 'd t = 'd jkind_const_desc

    val of_path : Path.t -> jkind_const_desc_lr

    (** This returns [true] iff both kinds have no with-bounds and they are
        shallowly equal. Normally, we want an equality check to happen only on
        values that are allowed on both the left and the right. But a type with
        no with-bounds is allowed on the left and the right, so we test for that
        condition first before doing the proper equality check.

        Note that this function IS NOT SEMANTIC EQUALITY - in particular it does
        not expand kind aliases, so it may return false for semantically equal
        kinds.  That's fine for the places where it is used (printing and a memo
        table), but be aware of this if adding new uses.
    *)
    val shallow_no_with_bounds_and_equal : 'd1 t -> 'd2 t -> bool

    include Allowance.Allow_disallow with type (_, _, 'd) sided = 'd t

    module Builtin : sig
      type nonrec t =
        { jkind : (allowed * allowed) t;
          name : string
        }

      (** This jkind is the top of the jkind lattice. All types have jkind
          [any].  But we cannot compile run-time manipulations of values of
          types with jkind [any]. *)
      val any : t

      (** Value of types of this jkind are not retained at all at runtime *)
      val void : t

      (** Value of types of this jkind can be scanned by the GC, but no other
          scannable axis information about them is known. *)
      val scannable : t

      (** This is the jkind of normal ocaml values or null pointers *)
      val value_or_null : t

      (** Same kind mod everything. *)
      val value_or_null_mod_everything : t

      (** This is the jkind of normal ocaml values *)
      val value : t

      (** Immutable non-float values that don't contain functions. *)
      val immutable_data : t

      (** Exceptions; crossing portability, contention, statelessness and
          visibility. *)
      val exn : t

      (** Atomically mutable non-float values that don't contain functions. *)
      val sync_data : t

      (** Mutable non-float values that don't contain functions. *)
      val mutable_data : t

      (** Values of types of this jkind are immediate on 64-bit platforms; on
          other platforms, we know nothing other than that it's a value. *)
      val immediate64 : t

      (** Values of types of this jkind are either immediate64 or null pointers
          *)
      val immediate64_or_null : t

      (** We know for sure that values of types of this jkind are always
          immediate *)
      val immediate : t

      (** Values of types of this jkind are either immediate or null pointers *)
      val immediate_or_null : t

      (** The jkind of unboxed 64-bit floats with no mode crossing. *)
      val float64 : t

      (** The jkind of unboxed 64-bit floats with mode crossing. *)
      val kind_of_unboxed_float : t

      (** The jkind of unboxed units with mode crossing. *)
      val kind_of_unboxed_unit : t

      (** The jkind of unboxed bools with mode crossing. *)
      val kind_of_unboxed_bool : t

      (** The jkind of unboxed 32-bit floats with no mode crossing. *)
      val float32 : t

      (** The jkind of unboxed 32-bit floats with mode crossing. *)
      val kind_of_unboxed_float32 : t

      (** The jkind of unboxed native-sized integers with no mode crossing. *)
      val word : t

      (** The jkind of unboxed native-sized integers with mode crossing. *)
      val kind_of_unboxed_nativeint : t

      (** The jkind of untagged immediates ([int#]) with no mode crossing. *)
      val untagged_immediate : t

      (** The jkind of untagged immediates ([int#]) with mode crossing. *)
      val kind_of_untagged_int : t

      (** The jkind of unboxed 8-bit integers with no mode crossing. *)
      val bits8 : t

      (** The jkind of unboxed 8-bit integers with mode crossing. *)
      val kind_of_unboxed_int8 : t

      (** The jkind of unboxed 16-bit integers with no mode crossing. *)
      val bits16 : t

      (** The jkind of unboxed 16-bit integers with mode crossing. *)
      val kind_of_unboxed_int16 : t

      (** The jkind of unboxed 32-bit integers with no mode crossing. *)
      val bits32 : t

      (** The jkind of unboxed 32-bit integers with mode crossing. *)
      val kind_of_unboxed_int32 : t

      (** The jkind of unboxed 64-bit integers with no mode crossing. *)
      val bits64 : t

      (** The jkind of unboxed 64-bit integers with mode crossing. *)
      val kind_of_unboxed_int64 : t

      (** The jkind of block indices with mode crossing. *)
      val kind_of_idx : t

      (** The jkind of unboxed 128-bit vectors with no mode crossing. *)
      val vec128 : t

      (** The jkind of unboxed 256-bit vectors with no mode crossing. *)
      val vec256 : t

      (** The jkind of unboxed 256-bit vectors with no mode crossing. *)
      val vec512 : t

      (** The jkind of unboxed 64-bit masks with no mode crossing. *)
      val mask : t

      (** The jkind of unboxed 128-bit vectors with mode crossing. *)
      val kind_of_unboxed_128bit_vectors : t

      (** The jkind of unboxed 256-bit vectors with mode crossing. *)
      val kind_of_unboxed_256bit_vectors : t

      (** The jkind of unboxed 512-bit vectors with mode crossing. *)
      val kind_of_unboxed_512bit_vectors : t

      (** The jkind of unboxed 64-bit masks with mode crossing. *)
      val kind_of_unboxed_mask : t

      (** A list of the core builtin jkinds exposed by predef. *)
      val builtins : t list

      (** A superset of [builtins], which also includes common kinds like
          [float64 mod everything] (the kind of [float#]). Used in printing and
          for memoization in subst. *)
      val common_jkinds : t list

      val of_attribute : Builtin_attributes.jkind_attribute -> t
    end
  end

  module Violation : sig
    module Sub_failure_reason : sig
      type t =
        | Axis_disagreement of Jkind_axis.Axis.packed
        | Layout_disagreement
        | With_bounds_on_left
        | Constrain_ran_out_of_fuel
    end

    type violation =
      | Not_a_subjkind :
          (allowed * 'r1) jkind * ('l * 'r2) jkind * Sub_failure_reason.t list
          -> violation
      | No_intersection : 'd jkind * ('l * allowed) jkind -> violation

    type nonrec t =
      { violation : violation;
        missing_cmi : Path.t option
      }
    (* [missing_cmi]: is this error a result of a missing cmi file?
       This is stored separately from the [violation] because it's
       used to change the behavior of [value_kind], and we don't
       want that function to inspect something that is purely about
       the choice of error message. (Though the [Path.t] payload *is*
       indeed just about the payload.) *)
  end

  module Jkind : sig
    include Allowance.Allow_disallow with type (_, _, 'd) sided = 'd jkind

    val try_allow_r : ('l * 'r) jkind -> ('l * allowed) jkind option

    (** Construct a jkind from a constant jkind, at quality [Not_best] *)
    val of_const :
      annotation:Parsetree.jkind_annotation option ->
      why:Jkind_intf.History.creation_reason ->
      quality:'d jkind_quality ->
      ran_out_of_fuel_during_normalize:bool ->
      'd Const.t ->
      'd jkind

    (** [get_const] returns a [Const.t] if the layout has no sort variables,
        returning [None] otherwise *)
    val get_const : 'd jkind -> 'd Const.t option

    (** Construct a jkind from a builtin kind, at quality [Best]. *)
    val of_builtin :
      why:Jkind_intf.History.creation_reason ->
      Const.Builtin.t -> ('a * disallowed) jkind

    val fresh_jkind :
      (allowed * allowed) jkind_desc ->
      annotation:Parsetree.jkind_annotation option ->
      why:Jkind_intf.History.creation_reason ->
      ('a * 'b) jkind

    val fresh_jkind_poly :
      ('a * 'b) jkind_desc ->
      annotation:Parsetree.jkind_annotation option ->
      why:Jkind_intf.History.creation_reason ->
      ('a * 'b) jkind

    val mk_annot : string -> Parsetree.jkind_annotation option

    val mark_best : ('l * 'r) jkind -> ('l * disallowed) jkind

    val map_type_expr :
      (type_expr -> type_expr) -> ('l * 'r) jkind -> ('l * 'r) jkind

    val has_with_bounds : jkind_l -> bool

    module Builtin : sig
      val any : why:Jkind_intf.History.any_creation_reason -> 'd jkind
      val any_with_nullability :
        Jkind_axis.Nullability.t ->
        why:Jkind_intf.History.any_creation_reason ->
        'd jkind
      val any_with_separability :
        Jkind_axis.Separability.t ->
        why:Jkind_intf.History.any_creation_reason ->
        'd jkind
      val void :
        why:Jkind_intf.History.void_creation_reason -> ('l * disallowed) jkind
      val scannable :
        why:Jkind_intf.History.scannable_creation_reason -> 'd Types.jkind
      val value_or_null :
        why:Jkind_intf.History.value_or_null_creation_reason -> 'd jkind
      val value : why:Jkind_intf.History.value_creation_reason -> 'd jkind
      val immutable_data :
        why:Jkind_intf.History.value_creation_reason -> 'd jkind
      val sync_data : why:Jkind_intf.History.value_creation_reason -> 'd jkind
      val mutable_data :
        why:Jkind_intf.History.value_creation_reason -> 'd jkind
      val immediate :
        why:Jkind_intf.History.immediate_creation_reason ->
        ('l * disallowed) jkind
      val immediate_or_null :
        why:Jkind_intf.History.immediate_or_null_creation_reason -> 'd jkind
      val product :
        why:Jkind_intf.History.product_creation_reason ->
        (type_expr * Mode.Modality.Const.t) list ->
        Jkind_types.Sort.t Jkind_types.Layout.t list ->
        jkind_l
      val product_of_any :
        why:Jkind_intf.History.product_creation_reason ->
        int ->
        jkind_l
    end

    val add_with_bounds :
      modality:Mode.Modality.Const.t ->
      type_expr:type_expr ->
      jkind_l ->
      jkind_l

    val for_non_float : why:Jkind_intf.History.value_creation_reason -> 'd jkind

    val for_boxed_record : label_declaration list -> jkind_l

    (* Shared type-level implementation of Steps B1-B4 from
       Note [With-bounds for GADTs].  Callers choose the projection target via
       [projected_params]: declaration parameters for boxed GADTs, or the
       already-instantiated head arguments for unboxed GADTs.
       [cstr_res = None] returns an empty substitution. *)
    val gadt_payload_subst :
      projected_params:Types.type_expr list ->
      cstr_res:Types.type_expr option ->
      payload_tys:Types.type_expr list ->
      get_free_vars:(Types.type_expr list -> TypeSet.t) ->
      (Types.type_expr * Types.type_expr) list

    val for_boxed_variant :
      loc:Location.t ->
      decl_params:Types.type_expr list ->
      type_apply:
        (Types.type_expr list ->
        Types.type_expr ->
        Types.type_expr list ->
        Types.type_expr) ->
      get_free_vars:(Types.type_expr list -> TypeSet.t) ->
      cstr_layouts:Types.cstr_layout array ->
      Types.constructor_declaration list ->
      Types.jkind_l

    val for_or_null_argument : Ident.t -> 'd jkind
    val for_or_null_payload : Path.t -> 'd jkind
    val for_variant_with_null_result :
      Path.t -> (Mode.Modality.Const.t * type_expr) list -> jkind_l

    val for_effect_arg : Ident.t -> 'd jkind

    (** The jkind of a float. *)
    val for_float : Ident.t -> jkind_l

    (** The jkind of a quoted expression, [_ expr]. *)
    val for_expr : Types.jkind_l

    (** The jkind for [array] type arguments. *)
    val for_array_argument : jkind_lr
  end

  include module type of Jkind
end

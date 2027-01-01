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

(* Typing of type definitions and primitive definitions *)

open Types
val transl_type_decl:
    Env.t -> Asttypes.rec_flag -> Parsetree.type_declaration list ->
    Typedtree.type_declaration list * Env.t * Shape.t list

val transl_exception:
    Env.t -> Parsetree.extension_constructor ->
    Typedtree.extension_constructor * Env.t * Shape.t

val transl_type_exception:
    Env.t ->
    Parsetree.type_exception -> Typedtree.type_exception * Env.t * Shape.t

val transl_type_extension:
    bool -> Env.t -> Location.t -> Parsetree.type_extension ->
    Typedtree.type_extension * Env.t * Shape.t list

type transl_value_decl_modal =
  | Str_primitive
  (** A primitive in structure, in which case the modality syntax is treated as
    modes, and the returned value description will have empty modalities. *)
  (* CR zqian: avoid the above hack *)
  | Sig_value of Mode.With_regionality.Const.t * Mode.Modality.Const.t
  (** A value description in a signature, in which case we require the mode of
      the structure that the value lives in, as well as the default modalities
      of the signature. *)

(** Returns a value description and the mode that the VD is based on, and a new
environment that contains the VD at the mode. *)
val transl_value_decl:
    Env.t -> modal:transl_value_decl_modal ->
    why:Jkind.History.concrete_creation_reason -> Location.t ->
    Parsetree.value_description ->
    Typedtree.value_description * Mode.With_regionality.Const.t * Env.t

(* If the [fixed_row_path] optional argument is provided,
   the [Parsetree.type_declaration] argument should satisfy [is_fixed_type] *)
val transl_with_constraint:
    Ident.t -> ?fixed_row_path:Path.t ->
    sig_env:Env.t -> sig_decl:Types.type_declaration ->
    outer_env:Env.t -> Parsetree.type_declaration ->
    Typedtree.type_declaration

val transl_package_constraint:
  loc:Location.t -> type_expr -> Types.type_declaration

val transl_jkind_decl:
  Env.t -> Parsetree.jkind_declaration ->
  Ident.t * Env.t * Typedtree.jkind_declaration

val transl_jkind_constraint:
  Ident.t -> Env.t -> Types.jkind_declaration -> Parsetree.jkind_declaration ->
  Typedtree.jkind_declaration

val abstract_type_decl:
  injective:bool ->
  jkind:jkind_l ->
  params:jkind_lr list ->
  type_declaration

val approx_type_decl:
    Env.t -> Parsetree.type_declaration list ->
    (Ident.t * type_declaration) list

val approx_jkind_decl : Parsetree.jkind_declaration -> Types.jkind_declaration

val check_recmod_typedecl:
    Env.t -> Location.t -> Ident.t list -> Path.t -> type_declaration -> unit

val check_recmod_jkind_decl:
    Env.t -> Location.t -> Ident.t list -> Path.t ->
    Types.jkind_declaration -> unit

(* Checks that constraints are respected in the [type_declaration] *)
val check_coherence:
    Env.t -> Location.t -> Path.t -> type_declaration -> unit

(* for fixed types *)
val is_fixed_type : Parsetree.type_declaration -> bool

type unrepresentable_constructor =
  | Unrepresentable_argument of int
  | Unrepresentable_argument_field of string

val update_constructor_representation :
  Env.t -> Location.t -> Types.constructor_arguments ->
  is_extension_constructor:bool ->
  Types.constructor_arguments * constant:bool *
  (Types.constructor_representation, unrepresentable_constructor) Result.t *
  Jkind.Sort.Const.t array option

type unrepresentable_record =
  | Unrepresentable_field of string

(* Instantiate the representation of a record whose representation at
   declaration time was undetermined because it has a field of kind [any] *)
val instance_record_representation:
    why:Jkind_intf.History.concrete_creation_reason -> old_repres:'rep ->
    Env.t -> Location.t -> 'rep Data_types.record_form ->
    (Types.label_declaration * Types.type_expr) list ->
    'rep

(* Defaults sort variables; returns [None] if non-representable. *)
val mixed_block_element_of_jkind :
    Env.t -> _ jkind -> mixed_block_element option

(* Does not default sorts or check whether the block can be constructed. *)
val compute_block_shape :
    Env.t -> (type_expr * Jkind_types.Kind_operator.t) list ->
    [ `Not_mixed | `Mixed of mixed_product_shape | `Undetermined ]

type native_repr_kind =
  Unboxed | Untagged | Unpacked | Unsafe_unextended | Fat_ptr

(* Records reason for a jkind representability requirement in errors. *)
type jkind_sort_loc =
  | Cstr_tuple of { unboxed : bool }
  | Record of { unboxed : bool }
  | Record_unboxed_product
  | Inlined_record of { unboxed : bool }
  | Mixed_product
  | External
  | External_with_layout_poly

type ('a, 'b) reaching_path = ('a, 'b) reaching_path_step list
and ('a, 'b) reaching_path_step =
  | Expands_to of 'a * 'b
  | Contains of 'b * 'a

type reaching_type_path = (type_expr, type_expr) reaching_path
type reaching_kind_path =
  (Path.t, Types.jkind_const_desc_lr) reaching_path

module Mixed_product_kind : sig
  type t =
    | Record
    | Cstr_tuple
    | Cstr_record
    | Module
    | Block
    | Tuple
end

val assert_mixed_product_support :
  Warnings.loc -> Mixed_product_kind.t -> value_prefix_len:int -> unit

type mixed_product_violation =
  | Runtime_support_not_enabled of Mixed_product_kind.t
  | Extension_constructor
  | Value_prefix_too_long of
      { value_prefix_len : int;
        max_value_prefix_len : int;
        mixed_product_kind : Mixed_product_kind.t;
      }
  | Insufficient_level of
      { required_layouts_level : Language_extension.maturity;
        mixed_product_kind : Mixed_product_kind.t;
      }

type bad_jkind_inference_location =
  | Check_constraints
  | Delayed_checks

type error =
    Repeated_parameter
  | Duplicate_constructor of string
  | Too_many_constructors
  | Duplicate_label of string
  | Unboxed_atomic_label
  | Inherit_unsupported
  | Inherit_in_inlined_record
  | Inherit_in_unboxed_record
  | Inherit_mutable_label
  | Inherit_with_represent_as_float_array
  | Recursive_abbrev of string * Env.t * reaching_type_path
  | Cycle_in_def of string * Env.t * reaching_type_path
  | Unboxed_recursion of string * Env.t * reaching_type_path
  | Definition_mismatch of type_expr * Env.t * Includecore.type_mismatch option
  | Constraint_failed of Env.t * Errortrace.unification_error
  | Inconsistent_constraint of Env.t * Errortrace.unification_error
  | Type_clash of Env.t * Errortrace.unification_error
  | Non_regular of {
      definition: Path.t;
      used_as: type_expr;
      defined_as: type_expr;
      reaching_path: reaching_type_path;
    }
  | Null_arity_external
  | Missing_native_external
  | Local_opt_with_mode_variable
  | Unbound_type_var of type_expr * type_declaration
  | Cannot_extend_private_type of Path.t
  | Not_extensible_type of Path.t
  | Extension_mismatch of Path.t * Env.t * Includecore.type_mismatch
  | Rebind_wrong_type of
      Longident.t * Env.t * Errortrace.unification_error
  | Rebind_mismatch of Longident.t * Path.t * Path.t
  | Rebind_private of Longident.t
  | Variance of Typedecl_variance.error
  | Unavailable_type_constructor of Path.t
  | Unbound_type_var_ext of type_expr * extension_constructor
  | Val_in_structure
  | Multiple_native_repr_attributes
  | Elide_void_on_non_void
  | Elide_void_in_return_position
  | All_external_arguments_elided
  | Bad_native_repr_attr of native_repr_kind
  | Deep_unbox_or_untag_attribute of native_repr_kind
  | Jkind_mismatch_of_type of Env.t * type_expr * Ikind.subjkind_error
  | Jkind_mismatch_of_path of
      { env : Env.t;
        path : Path.t;
        err : Ikind.subjkind_error;
        inherit_hint : bool
      }
  | Jkind_mismatch_due_to_bad_inference of
      Env.t * type_expr * Jkind.Violation.t * bad_jkind_inference_location
  | Jkind_sort of
      { env : Env.t
      ; kloc : jkind_sort_loc
      ; typ : type_expr
      ; err : Jkind.Violation.t
      }
  | Invalid_jkind_in_block of type_expr * Jkind.Sort.Const.t * jkind_sort_loc
  | Illegal_mixed_product of mixed_product_violation
  | Separability of Typedecl_separability.error
  | Bad_unboxed_attribute of string
  | Poly_not_yet_implemented
  | Boxed_and_unboxed
  | Nonrec_gadt
  | Invalid_private_row_declaration of type_expr
  | Local_not_enabled
  | Unexpected_layout_any_in_primitive of string
  | Useless_layout_poly
  | Bad_or_null_attribute of string
  | Zero_alloc_attr_unsupported of Builtin_attributes.zero_alloc_attribute
  | Zero_alloc_attr_non_function
  | Zero_alloc_attr_bad_user_arity
  | Invalid_reexport of
      { definition: Path.t
      ; expected: Path.t
      }
  | Non_abstract_reexport of Path.t
  | Unsafe_mode_crossing_on_invalid_type_kind
  | Illegal_baggage of Env.t * jkind_l
  | No_unboxed_version of Path.t
  | Atomic_field_must_be_mutable of string
  | Constructor_submode_failed of Mode.With_regionality.error
  | Non_value_atomic_field
  | Layout_poly_unsupported
  | Recursive_jkind_definition of Path.t * Env.t * reaching_kind_path
  | Bad_represent_as_float_array_attribute

module Error : sig
    type exn += private In_context of Location.t * error

  val log_or_raise : Location.t -> error -> unit
  val log_and_raise : Location.t -> error -> 'a
end

val report_error: loc:Location.t -> error -> Location.report

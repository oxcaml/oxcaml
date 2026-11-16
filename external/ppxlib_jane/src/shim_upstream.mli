open Astlib
open Ppxlib_ast.Asttypes
open Ppxlib_ast.Parsetree

(** This file can have a different implementation in the Jane Street experimental compiler
    and the upstream compiler, allowing ppxes to easily work with both versions *)

(** When you change one of [shim_upstream.{ml,mli}], please also consider if you need to
    make changes to the corresponding [shim_oxcaml.{ml,mli}]. *)

module Longident : sig
  type t = Ast_504.Longident.t =
    | Lident of string
    | Ldot of t loc * string loc
    | Lapply of t loc * t loc

  val flatten : t -> string list
  val parse : string -> t
  val to_parsetree : t -> Longident.t
  val of_parsetree : Longident.t -> t
end

module Mode : sig
  (** The modes that can go on function arguments or return types *)
  type t =
    | Pmode of string
    | Pmode_var of string
    | Pmode_bounded of bounded

  and bounded =
    { pmode_upper : bound
    ; pmode_lower : bound
    }

  and bound = bound_elem list

  and bound_elem =
    | Pbound_var of bound_var
    | Pbound_const of string loc list

  and bound_var =
    { pbound_morph : string loc option
    ; pbound_var : string loc
    ; pbound_mod : string loc list
    }
end

module Modes : sig
  type t = Mode.t loc list

  val none : t
  val local : loc:Location.t -> t
end

module Modality : sig
  (** The modalities that can go on constructor fields *)
  type t = Modality of string [@@unboxed]
end

module Modalities : sig
  type t = Modality.t loc list

  val none : t
  val portable : loc:Location.t -> t
end

module Include_kind : sig
  type t =
    | Structure
    | Functor
end

(** Function arguments; a value of this type represents:
    - [arg_mode arg_type -> ...] when [arg_label] is {{!Asttypes.arg_label.Nolabel}
      [Nolabel]},
    - [l:arg_mode arg_type -> ...] when [arg_label] is {{!Asttypes.arg_label.Labelled}
      [Labelled]}, and
    - [?l:arg_mode arg_type -> ...] when [arg_label] is {{!Asttypes.arg_label.Optional}
      [Optional]}. *)
type arrow_argument =
  { arg_label : arg_label
  ; arg_modes : Modes.t
  ; arg_type : core_type
  }

(** Function return types; a value of this type represents
    [... -> result_mode result_type]. *)
type arrow_result =
  { result_modes : Modes.t
  ; result_type : core_type
  }

(** A list of this type is stored in the [Pcstr_tuple] constructor of
    [constructor_arguments]. With JS extensions, fields in constructors can contain
    modalities. *)
module Pcstr_tuple_arg : sig
  type t = core_type

  val extract_modalities : t -> Modalities.t * core_type
  val to_core_type : t -> core_type
  val of_core_type : core_type -> t
  val map_core_type : t -> f:(core_type -> core_type) -> t
  val map_core_type_extra : t -> f:(core_type -> core_type * 'a) -> t * 'a

  (** [loc] is ignored if there is no modality. *)
  val create : loc:Location.t -> modalities:Modalities.t -> type_:core_type -> t
end

(** This is an interface around the [Parsetree.label_declaration] type, describing one
    label in a record declaration. *)
module Label_declaration : sig
  val extract_modalities : label_declaration -> Modalities.t * label_declaration

  val create
    :  loc:Location.t
    -> name:string Location.loc
    -> mutable_:mutable_flag
    -> modalities:Modalities.t
    -> type_:core_type
    -> label_declaration
end

module Value_description : sig
  val extract_modalities : value_description -> Modalities.t * value_description

  val create
    :  loc:Location.t
    -> name:string Location.loc
    -> type_:core_type
    -> modalities:Modalities.t
    -> prim:string list
    -> value_description
end

module Module_declaration : sig
  type t =
    { pmd_name : string option loc
    ; pmd_type : module_type
    ; pmd_modalities : Modalities.t
    ; pmd_attributes : attributes (** [... [\@\@id1] [\@\@id2]] *)
    ; pmd_loc : Location.t
    }

  val to_parsetree : t -> module_declaration
  val of_parsetree : module_declaration -> t
end

module Value_binding : sig
  val extract_modes : value_binding -> Modes.t * value_binding

  val create
    :  loc:Location.t
    -> pat:pattern
    -> expr:expression
    -> constraint_:value_constraint option
    -> modes:Modes.t
    -> value_binding
end

type jkind_annotation_desc =
  | Pjk_default
  | Pjk_abbreviation of Astlib.Longident.t loc
  | Pjk_operator of jkind_annotation * string loc list
  | Pjk_mod of jkind_annotation * Modes.t
  | Pjk_with of jkind_annotation * core_type * Modalities.t
  | Pjk_kind_of of core_type
  | Pjk_product of jkind_annotation list
  | Pjk_inherit of jkind_annotation

and jkind_annotation =
  { pjka_loc : Location.t
  ; pjka_desc : jkind_annotation_desc
  }

and jkind_declaration =
  { pjkind_name : string loc
  ; pjkind_manifest : jkind_annotation option
  ; pjkind_attributes : attributes
  ; pjkind_loc : Location.t
  }

type law_flag =
  | Testable
  | Provable

type law_declaration =
  { plaw_flag : law_flag
  ; plaw_name : string loc
  ; plaw_params : (string loc * core_type option) list
  ; plaw_assumptions : expression list
  ; plaw_conclusion : expression
  ; plaw_attributes : attributes
  ; plaw_loc : Location.t
  }

module Type_declaration : sig
  type t =
    { ptype_name : string loc
    ; ptype_params : (core_type * (variance * injectivity)) list
    ; ptype_cstrs : (core_type * core_type * Location.t) list
    ; ptype_kind : type_kind
    ; ptype_private : private_flag
    ; ptype_manifest : core_type option
    ; ptype_attributes : attributes
    ; ptype_jkind_annotation : jkind_annotation option
    ; ptype_loc : Location.t
    }

  val of_parsetree : type_declaration -> t
  val to_parsetree : t -> type_declaration
  val extract_jkind_annotation : type_declaration -> jkind_annotation option
end

module Constant : sig
  type t =
    | Pconst_integer of string * char option
    | Pconst_unboxed_integer of string * char
    | Pconst_char of char
    | Pconst_untagged_char of char
    | Pconst_string of string * Location.t * string option
    | Pconst_float of string * char option
    | Pconst_unboxed_float of string * char option

  val of_parsetree : constant -> t
  val to_parsetree : t -> constant
end

(** Match and construct [Pexp_function], as in the OCaml parsetree at or after 5.2. *)
module Pexp_function : sig
  type function_param_desc =
    | Pparam_val of arg_label * expression option * pattern
    | Pparam_newtype of string loc * jkind_annotation option

  type function_param =
    { pparam_loc : Location.t
    ; pparam_desc : function_param_desc
    }

  type nonrec type_constraint = type_constraint =
    | Pconstraint of core_type
    | Pcoerce of core_type option * core_type

  module Function_constraint : sig
    type t =
      { mode_annotations : Modes.t
      ; ret_mode_annotations : Modes.t
      ; ret_type_constraint : type_constraint option
      }

    val none : t
    val is_none : t -> bool
  end

  type nonrec function_body = function_body =
    | Pfunction_body of expression
    | Pfunction_cases of case list * Location.t * attributes

  val to_parsetree
    :  params:function_param list
    -> constraint_:Function_constraint.t
    -> body:function_body
    -> expression_desc

  val of_parsetree
    :  expression_desc
    -> loc:Location.t
    -> (function_param list * Function_constraint.t * function_body) option
end

type nonrec access_flag =
  | Immutable_access
  | Mutable_access
  | Atomic_access

type block_access =
  | Baccess_field of Astlib.Longident.t loc
  | Baccess_block of access_flag * expression

type unboxed_access = Uaccess_unboxed_field of Astlib.Longident.t loc

type why_safe =
  | Assumed_safe
  | Proven_safe

module Core_type_desc : sig
  type t =
    | Ptyp_any of jkind_annotation option
    | Ptyp_var of string * jkind_annotation option
    | Ptyp_arrow of arg_label * core_type * core_type * Modes.t * Modes.t
    | Ptyp_tuple of (string option * core_type) list
    | Ptyp_unboxed_tuple of (string option * core_type) list
    | Ptyp_constr of Astlib.Longident.t loc * core_type list
    | Ptyp_object of object_field list * closed_flag
    | Ptyp_class of Astlib.Longident.t loc * core_type list
    | Ptyp_alias of core_type * string loc option * jkind_annotation option
    | Ptyp_variant of row_field list * closed_flag * label list option
    | Ptyp_poly of (string loc * jkind_annotation option) list * core_type
    | Ptyp_newlayout of string loc list * core_type
    | Ptyp_package of package_type
    | Ptyp_quote of core_type
    | Ptyp_splice of core_type
    | Ptyp_of_kind of jkind_annotation
    | Ptyp_repr of string loc list * core_type
    | Ptyp_extension of extension

  val of_parsetree : core_type_desc -> t
  val to_parsetree : t -> core_type_desc
end

module Core_type : sig
  type t =
    { ptyp_desc : Core_type_desc.t
    ; ptyp_loc : Location.t
    ; ptyp_loc_stack : Location.t list
    ; ptyp_attributes : attributes
    }

  val of_parsetree : core_type -> t
  val to_parsetree : t -> core_type
end

module Pattern_desc : sig
  type t =
    | Ppat_any
    | Ppat_var of string loc
    | Ppat_alias of pattern * string loc
    | Ppat_constant of constant
    | Ppat_interval of constant * constant
    | Ppat_unboxed_unit
    | Ppat_unboxed_bool of bool
    | Ppat_tuple of (string option * pattern) list * closed_flag
    | Ppat_unboxed_tuple of (string option * pattern) list * closed_flag
    | Ppat_construct of
        Astlib.Longident.t loc
        * ((string loc * jkind_annotation option) list * pattern) option
    | Ppat_variant of label * pattern option
    | Ppat_record of (Astlib.Longident.t loc * pattern) list * closed_flag
    | Ppat_record_unboxed_product of (Astlib.Longident.t loc * pattern) list * closed_flag
    | Ppat_array of mutable_flag * pattern list
    | Ppat_or of pattern * pattern
    | Ppat_constraint of pattern * core_type option * Modes.t
    | Ppat_type of Astlib.Longident.t loc
    | Ppat_addr of mutable_flag * pattern
    | Ppat_deref of pattern
    | Ppat_alias_deref of pattern * string loc
    | Ppat_lazy of pattern
    | Ppat_unpack of string option loc
    | Ppat_exception of pattern
    | Ppat_extension of extension
    | Ppat_open of Astlib.Longident.t loc * pattern

  val of_parsetree : pattern_desc -> t
  val to_parsetree : loc:Location.t -> t -> pattern_desc
end

module Expression_desc : sig
  (* TODO: Fully support comprehensions upstream. *)
  type comprehension_expression = private
    | Pcomp_list_comprehension of unit
    | Pcomp_array_comprehension of unit

  type t =
    | Pexp_ident of Astlib.Longident.t loc
    | Pexp_constant of constant
    | Pexp_let of mutable_flag * rec_flag * value_binding list * expression
    | Pexp_function of
        Pexp_function.function_param list
        * Pexp_function.Function_constraint.t
        * Pexp_function.function_body
    | Pexp_apply of expression * (arg_label * expression) list
    | Pexp_match of expression * case list
    | Pexp_try of expression * case list
    | Pexp_unboxed_unit
    | Pexp_unboxed_bool of bool
    | Pexp_tuple of (string option * expression) list
    | Pexp_unboxed_tuple of (string option * expression) list
    | Pexp_construct of Astlib.Longident.t loc * expression option
    | Pexp_variant of label * expression option
    | Pexp_record of (Astlib.Longident.t loc * expression) list * expression option
    | Pexp_record_unboxed_product of
        (Astlib.Longident.t loc * expression) list * expression option
    | Pexp_field of expression * Astlib.Longident.t loc
    | Pexp_unboxed_field of expression * Astlib.Longident.t loc
    | Pexp_setfield of expression * Astlib.Longident.t loc * expression
    | Pexp_array of mutable_flag * expression list
    | Pexp_idx of block_access * unboxed_access list
    | Pexp_ifthenelse of expression * expression * expression option
    | Pexp_sequence of expression * expression
    | Pexp_while of expression * expression
    | Pexp_for of pattern * expression * expression * direction_flag * expression
    | Pexp_constraint of expression * core_type option * Modes.t
    | Pexp_coerce of expression * core_type option * core_type
    | Pexp_send of expression * label loc
    | Pexp_new of Astlib.Longident.t loc
    | Pexp_setvar of label loc * expression
    | Pexp_override of (label loc * expression) list
    | Pexp_letmodule of string option loc * module_expr * expression
    | Pexp_letexception of extension_constructor * expression
    | Pexp_assert of expression
    | Pexp_lazy of expression
    | Pexp_poly of expression * core_type option
    | Pexp_object of class_structure
    | Pexp_newtype of string loc * jkind_annotation option * expression
    | Pexp_pack of module_expr
    | Pexp_open of open_declaration * expression
    | Pexp_letop of letop
    | Pexp_extension of extension
    | Pexp_unreachable
    | Pexp_stack of expression
    | Pexp_safe of why_safe * expression
    | Pexp_comprehension of comprehension_expression
    | Pexp_overwrite of expression * expression
    | Pexp_quote of expression
    | Pexp_splice of expression
    | Pexp_hole
    | Pexp_borrow of expression

  val of_parsetree : expression_desc -> loc:Location.t -> t
  val to_parsetree : loc:Location.t -> t -> expression_desc
end

module Type_kind : sig
  type t =
    | Ptype_abstract
    | Ptype_variant of constructor_declaration list
    | Ptype_record of label_declaration list
    | Ptype_record_unboxed_product of label_declaration list
    | Ptype_open

  val of_parsetree : type_kind -> t
  val to_parsetree : t -> type_kind
end

module Constructor_declaration : sig
  val extract_vars_with_jkind_annotations
    :  constructor_declaration
    -> (string loc * jkind_annotation option) list

  val create
    :  name:string loc
    -> vars:(string loc * jkind_annotation option) list
    -> args:constructor_arguments
    -> res:core_type option
    -> loc:Location.t
    -> constructor_declaration
end

module Include_infos : sig
  type 'a t =
    { pincl_kind : Include_kind.t
    ; pincl_mod : 'a
    ; pincl_loc : Location.t
    ; pincl_attributes : attributes
    }

  val of_parsetree : 'a include_infos -> 'a t
  val to_parsetree : 'a t -> 'a include_infos
end

module Signature_item_desc : sig
  type t =
    | Psig_value of value_description
    | Psig_type of rec_flag * type_declaration list
    | Psig_typesubst of type_declaration list
    | Psig_typext of type_extension
    | Psig_exception of type_exception
    | Psig_module of module_declaration
    | Psig_modsubst of module_substitution
    | Psig_recmodule of module_declaration list
    | Psig_modtype of module_type_declaration
    | Psig_modtypesubst of module_type_declaration
    | Psig_open of open_description
    | Psig_include of include_description * Modalities.t
    | Psig_class of class_description list
    | Psig_class_type of class_type_declaration list
    | Psig_attribute of attribute
    | Psig_extension of extension * attributes
    | Psig_jkind of jkind_declaration
    | Psig_law of law_declaration

  val of_parsetree : signature_item_desc -> t
  val to_parsetree : t -> signature_item_desc
end

module Signature : sig
  type t =
    { psg_modalities : Modalities.t
    ; psg_items : signature_item list
    ; psg_loc : Location.t
    }

  val of_parsetree : signature -> t
  val to_parsetree : t -> signature
end

module Structure_item_desc : sig
  type t =
    | Pstr_eval of expression * attributes
    | Pstr_value of rec_flag * value_binding list
    | Pstr_primitive of value_description
    | Pstr_type of rec_flag * type_declaration list
    | Pstr_typext of type_extension
    | Pstr_exception of type_exception
    | Pstr_module of module_binding
    | Pstr_recmodule of module_binding list
    | Pstr_modtype of module_type_declaration
    | Pstr_open of open_declaration
    | Pstr_class of class_declaration list
    | Pstr_class_type of class_type_declaration list
    | Pstr_include of include_declaration
    | Pstr_attribute of attribute
    | Pstr_extension of extension * attributes
    | Pstr_jkind of jkind_declaration
    | Pstr_law of law_declaration

  val of_parsetree : structure_item_desc -> t
  val to_parsetree : t -> structure_item_desc
end

module Functor_parameter : sig
  type t =
    | Unit
    | Named of string option loc * module_type * Modes.t

  val to_parsetree : t -> functor_parameter
  val of_parsetree : functor_parameter -> t
end

module With_constraint : sig
  type t =
    | Pwith_type of Astlib.Longident.t loc * type_declaration
    | Pwith_module of Astlib.Longident.t loc * Astlib.Longident.t loc
    | Pwith_modtype of Astlib.Longident.t loc * module_type
    | Pwith_jkind of Astlib.Longident.t loc * jkind_declaration
    | Pwith_modtypesubst of Astlib.Longident.t loc * module_type
    | Pwith_typesubst of Astlib.Longident.t loc * type_declaration
    | Pwith_modsubst of Astlib.Longident.t loc * Astlib.Longident.t loc
    | Pwith_jkindsubst of Astlib.Longident.t loc * jkind_declaration

  val of_parsetree : with_constraint -> t
end

module Module_type_desc : sig
  type t =
    | Pmty_ident of Astlib.Longident.t loc
    | Pmty_signature of signature
    | Pmty_functor of functor_parameter * module_type * Modes.t
    | Pmty_with of module_type * With_constraint.t list
    | Pmty_typeof of module_expr
    | Pmty_extension of extension
    | Pmty_alias of Astlib.Longident.t loc
    | Pmty_strengthen of module_type * Astlib.Longident.t loc

  val of_parsetree : module_type_desc -> t
  val to_parsetree : loc:Location.t -> t -> module_type_desc
end

module Module_expr_desc : sig
  (* TODO: Fully support module instances upstream. *)
  type module_instance = private Module_instance

  type t =
    | Pmod_ident of Astlib.Longident.t loc
    | Pmod_structure of structure
    | Pmod_functor of functor_parameter * module_expr
    | Pmod_apply of module_expr * module_expr
    | Pmod_apply_unit of module_expr
    | Pmod_constraint of module_expr * module_type option * Modes.t
    | Pmod_unpack of expression
    | Pmod_extension of extension
    | Pmod_hole
    | Pmod_instance of module_instance

  val of_parsetree : module_expr_desc -> t
  val to_parsetree : loc:Location.t -> t -> module_expr_desc
end

module Ast_traverse : sig
  module Jane_street_extensions0 (T : sig
      type 'a t
    end) : sig
    class type t = object
      method jkind_declaration : jkind_declaration T.t
      method jkind_annotation : jkind_annotation T.t
      method jkind_annotation_desc : jkind_annotation_desc T.t
      method function_body : function_body T.t
      method function_constraint : Pexp_function.Function_constraint.t T.t
      method type_constraint : type_constraint T.t
      method mode_const : string T.t
      method mode_var : string T.t
      method mode_morph : string T.t
      method mode : Mode.t T.t
      method mode_bounded : Mode.bounded T.t
      method mode_bound : Mode.bound T.t
      method mode_bound_elem : Mode.bound_elem T.t
      method mode_bound_var : Mode.bound_var T.t
      method modes : Modes.t T.t
      method modality : Modality.t T.t
      method modalities : Modalities.t T.t
      method signature_items : signature_item list T.t
    end
  end

  module Jane_street_extensions0_ctx (T : sig
      type ('a, 'b) t
    end) : sig
    class type ['ctx] t = object
      method jkind_declaration : ('ctx, jkind_declaration) T.t
      method jkind_annotation : ('ctx, jkind_annotation) T.t
      method jkind_annotation_desc : ('ctx, jkind_annotation_desc) T.t
      method function_body : ('ctx, function_body) T.t
      method function_constraint : ('ctx, Pexp_function.Function_constraint.t) T.t
      method type_constraint : ('ctx, type_constraint) T.t
      method mode_const : ('ctx, string) T.t
      method mode_var : ('ctx, string) T.t
      method mode_morph : ('ctx, string) T.t
      method mode : ('ctx, Mode.t) T.t
      method mode_bounded : ('ctx, Mode.bounded) T.t
      method mode_bound : ('ctx, Mode.bound) T.t
      method mode_bound_elem : ('ctx, Mode.bound_elem) T.t
      method mode_bound_var : ('ctx, Mode.bound_var) T.t
      method modes : ('ctx, Modes.t) T.t
      method modality : ('ctx, Modality.t) T.t
      method modalities : ('ctx, Modalities.t) T.t
      method signature_items : ('ctx, signature_item list) T.t
    end
  end

  module Jane_street_extensions1 (T : sig
      type ('a, 'b) t
    end) : sig
    class type ['a] t = object
      method jkind_declaration : (jkind_declaration, 'a) T.t
      method jkind_annotation : (jkind_annotation, 'a) T.t
      method jkind_annotation_desc : (jkind_annotation_desc, 'a) T.t
      method function_body : (function_body, 'a) T.t
      method function_constraint : (Pexp_function.Function_constraint.t, 'a) T.t
      method type_constraint : (type_constraint, 'a) T.t
      method mode_const : (string, 'a) T.t
      method mode_var : (string, 'a) T.t
      method mode_morph : (string, 'a) T.t
      method mode : (Mode.t, 'a) T.t
      method mode_bounded : (Mode.bounded, 'a) T.t
      method mode_bound : (Mode.bound, 'a) T.t
      method mode_bound_elem : (Mode.bound_elem, 'a) T.t
      method mode_bound_var : (Mode.bound_var, 'a) T.t
      method modes : (Modes.t, 'a) T.t
      method modality : (Modality.t, 'a) T.t
      method modalities : (Modalities.t, 'a) T.t
      method signature_items : (signature_item list, 'a) T.t
    end
  end

  module Jane_street_extensions1_ctx (T : sig
      type ('a, 'b, 'c) t
    end) : sig
    class type ['ctx, 'res] t = object
      method jkind_declaration : ('ctx, jkind_declaration, 'res) T.t
      method jkind_annotation : ('ctx, jkind_annotation, 'res) T.t
      method jkind_annotation_desc : ('ctx, jkind_annotation_desc, 'res) T.t
      method function_body : ('ctx, function_body, 'res) T.t
      method function_constraint : ('ctx, Pexp_function.Function_constraint.t, 'res) T.t
      method type_constraint : ('ctx, type_constraint, 'res) T.t
      method mode_const : ('ctx, string, 'res) T.t
      method mode_var : ('ctx, string, 'res) T.t
      method mode_morph : ('ctx, string, 'res) T.t
      method mode : ('ctx, Mode.t, 'res) T.t
      method mode_bounded : ('ctx, Mode.bounded, 'res) T.t
      method mode_bound : ('ctx, Mode.bound, 'res) T.t
      method mode_bound_elem : ('ctx, Mode.bound_elem, 'res) T.t
      method mode_bound_var : ('ctx, Mode.bound_var, 'res) T.t
      method modes : ('ctx, Modes.t, 'res) T.t
      method modality : ('ctx, Modality.t, 'res) T.t
      method modalities : ('ctx, Modalities.t, 'res) T.t
      method signature_items : ('ctx, signature_item list, 'res) T.t
    end
  end

  module Ts : sig
    module Map : sig
      type 'a t = 'a Ppxlib_traverse_builtins.T.map
    end

    module Iter : sig
      type 'a t = 'a Ppxlib_traverse_builtins.T.iter
    end

    module Fold : sig
      type ('a, 'b) t = ('b, 'a) Ppxlib_traverse_builtins.T.fold
    end

    module Fold_map : sig
      type ('a, 'b) t = ('b, 'a) Ppxlib_traverse_builtins.T.fold_map
    end

    module Map_with_context : sig
      type ('a, 'b) t = ('a, 'b) Ppxlib_traverse_builtins.T.map_with_context
    end

    module Lift : sig
      type ('a, 'b) t = ('a, 'b) Ppxlib_traverse_builtins.T.lift
    end

    module Lift_map_with_context : sig
      type ('a, 'b, 'c) t = ('a, 'b, 'c) Ppxlib_traverse_builtins.T.lift_map_with_context
    end
  end

  class virtual map : object
    inherit Ppxlib_ast.Ast.map
    inherit Jane_street_extensions0(Ts.Map).t
  end

  class virtual iter : object
    inherit Ppxlib_ast.Ast.iter
    inherit Jane_street_extensions0(Ts.Iter).t
  end

  class virtual ['ctx] fold : object
    inherit ['ctx] Ppxlib_ast.Ast.fold
    inherit ['ctx] Jane_street_extensions0_ctx(Ts.Fold).t
  end

  class virtual ['ctx] fold_map : object
    inherit ['ctx] Ppxlib_ast.Ast.fold_map
    inherit ['ctx] Jane_street_extensions0_ctx(Ts.Fold_map).t
  end

  class virtual ['ctx] map_with_context : object
    inherit ['ctx] Ppxlib_ast.Ast.map_with_context
    inherit ['ctx] Jane_street_extensions0_ctx(Ts.Map_with_context).t
  end

  class virtual ['res] lift : object
    inherit ['res] Ppxlib_ast.Ast.lift
    inherit ['res] Jane_street_extensions1(Ts.Lift).t
  end

  class virtual ['ctx, 'res] lift_map_with_context : object
    inherit ['ctx, 'res] Ppxlib_ast.Ast.lift_map_with_context
    inherit ['ctx, 'res] Jane_street_extensions1_ctx(Ts.Lift_map_with_context).t
  end
end

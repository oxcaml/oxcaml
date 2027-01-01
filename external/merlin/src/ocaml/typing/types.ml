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

(* Representation of types and declarations *)

open Allowance
open Asttypes

module Rigid_name = struct
  type unknown_id = Shape.Uid.t

  type t =
    | Atom of
        { constr : Path.t;
          arg_index : int
        }
    | KAtom of Path.t
    | Param of int
    | Provenance of
        { id : int;
          ty : Format_doc.doc;
          plural : bool
        }
    | Unknown of unknown_id

  let compare a b =
    if a == b
    then 0
    else
      match a, b with
      | Atom a1, Atom a2 ->
        let h = Path.compare a1.constr a2.constr in
        if h != 0 then h else Int.compare a1.arg_index a2.arg_index
      | KAtom p1, KAtom p2 -> Path.compare p1 p2
      | Param x, Param y -> Int.compare x y
      | Provenance x, Provenance y -> Int.compare x.id y.id
      | Atom _, _ -> -1
      | _, Atom _ -> 1
      | KAtom _, _ -> -1
      | _, KAtom _ -> 1
      | Param _, _ -> -1
      | _, Param _ -> 1
      | Provenance _, _ -> -1
      | _, Provenance _ -> 1
      | Unknown x, Unknown y -> Shape.Uid.compare x y

  let to_string = function
    | Atom { constr; arg_index } ->
      let constr_s = Format_doc.asprintf "%a" Path.print constr in
      Printf.sprintf "%s.%d" constr_s arg_index
    | KAtom path ->
      let path_s = Format_doc.asprintf "%a" Path.print path in
      Printf.sprintf "katom[%s]" path_s
    | Param i -> Printf.sprintf "param[%d]" i
    | Provenance { id; ty; plural = _ } ->
      Format_doc.asprintf "provenance[%d:%a]" id Format_doc.pp_doc ty
    | Unknown id ->
      Format.asprintf "unknown[%a]" Shape.Uid.print id

  let atomic constr arg_index = Atom { constr; arg_index }

  let katom path = KAtom path

  let param i = Param i

  let provenance ~id ~ty ~plural = Provenance { id; ty; plural }

  let unknown uid = Unknown uid
end

module Ldd = struct
  module Name = Rigid_name

  include (Ldd.Make (Rigid_name) :
             Ldd_intf.S with module Name := Rigid_name)
end

type constructor_ikind =
  { base : Ldd.node;
    coeffs : Ldd.node array;
  }

type constructor_ikind_entry =
  | Constructor_ikind of constructor_ikind
  | No_constructor_ikind of string

type type_ikind = constructor_ikind_entry

let ikinds_todo (message : string) : type_ikind =
  if !Clflags.ikinds_debug then
    Format.eprintf "[ikinds-todo] %s@." message;
  No_constructor_ikind message

type atomic =
  | Nonatomic
  | Atomic

type mutability =
  | Immutable
  | Mutable of
      { mode : Mode.With_regionality.Comonadic.lr
      ; atomic : atomic
      }

let is_mutable = function
  | Immutable -> false
  | Mutable _ -> true

let is_atomic = function
  | Immutable -> false
  | Mutable { atomic = Atomic; mode = _ } -> true
  | Mutable { atomic = Nonatomic; mode = _ } -> false

(** Takes [m0] which is the parameter of [let mutable], returns the
    mode of new values in future writes. *)
let mutable_mode m0 : _ Mode.With_regionality.t =
  { comonadic = m0
  ; monadic = Mode.With_regionality.Monadic.(min |> allow_left |> allow_right)
  }

(* Type expressions for the core language *)

type mod_bounds =
  { crossing : Mode.Crossing.t;
    externality: Jkind_axis.Externality.t;
  }

module With_bounds_type_info = struct
  type t = { bounds_mask : Axis_lattice.t } [@@unboxed]

  let join { bounds_mask = bounds1 } { bounds_mask = bounds2 } =
    { bounds_mask = Axis_lattice.join bounds1 bounds2 }
end

type transient_expr =
  { mutable desc: type_desc;
    mutable level: int;
    mutable scope: scope_field;
    id: int }

and scope_field = int
  (* bit field: 27 bits for scope (Ident.highest_scope = 100_000_000)
     and at least 4 marks *)

and type_expr = transient_expr

and type_desc =
  | Tvar of { name : string option; jkind : jkind_lr }
  | Tarrow of arrow_desc * type_expr * type_expr * commutable
  | Ttuple of (string option * type_expr) list
  | Tunboxed_tuple of (string option * type_expr) list
  | Tconstr of Path.t * type_expr list * abbrev_memo ref
  | Tmod of type_expr * mod_bounds
  | Tobject of type_expr * (Path.t * type_expr list) option ref
  | Tfield of string * field_kind * type_expr * type_expr
  | Tquote of type_expr
  | Tsplice of type_expr
  | Tquote_eval of type_expr
  | Tnil
  | Tlink of type_expr
  | Tsubst of type_expr * type_expr option
  | Tvariant of row_desc
  | Tunivar of { name : string option; jkind : jkind_lr }
  | Tpoly of type_expr * type_expr list
  | Trepr of type_expr * Jkind_types.Sort.univar list
  | Tpackage of package
  | Tof_kind of jkind_lr
  | Tbox of type_expr

and arg_label =
  | Nolabel
  | Labelled of string
  | Optional of string
  | Position of string

and arrow_desc =
  arg_label * Mode.With_locality.lr * Mode.With_locality.lr

and package =
    { pack_path : Path.t;
      pack_cstrs : (string list * type_expr) list }

and row_desc =
    { row_fields: (label * row_field) list;
      row_more: type_expr;
      row_closed: bool;
      row_fixed: fixed_explanation option;
      row_name: (Path.t * type_expr list) option }
and fixed_explanation =
  | Univar of type_expr
  | Fixed_private
  | Reified of Path.t
  | Rigid
  | Fixed_existential
and row_field = [`some] row_field_gen
and row_field_cell = [`some | `none] row_field_gen ref
and _ row_field_gen =
    RFpresent : type_expr option -> [> `some] row_field_gen
  | RFeither :
      { no_arg: bool;
        arg_type: type_expr list;
        matched: bool;
        ext: row_field_cell} -> [> `some] row_field_gen
  | RFabsent : [> `some] row_field_gen
  | RFnone : [> `none] row_field_gen

and abbrev_memo =
    Mnil
  | Mcons of private_flag * Path.t * type_expr * type_expr * abbrev_memo
  | Mlink of abbrev_memo ref

and any = [`some | `none | `var]
and field_kind = [`some|`var] field_kind_gen
and _ field_kind_gen =
    FKvar : {mutable field_kind: any field_kind_gen} -> [> `var] field_kind_gen
  | FKprivate : [> `none] field_kind_gen  (* private method; only under FKvar *)
  | FKpublic  : [> `some] field_kind_gen  (* public method *)
  | FKabsent  : [> `some] field_kind_gen  (* hidden private method *)

and commutable = [`some|`var] commutable_gen
and _ commutable_gen =
    Cok      : [> `some] commutable_gen
  | Cunknown : [> `none] commutable_gen
  | Cvar : {mutable commu: any commutable_gen} -> [> `var] commutable_gen

(* jkinds *)

and jkind_history =
  | Interact of
      { reason : Jkind_intf.History.interact_reason;
        jkind1 : jkind_desc_packed;
        history1 : jkind_history;
        jkind2 : jkind_desc_packed;
        history2 : jkind_history
      }
  | Creation of Jkind_intf.History.creation_reason

(* See [With_bounds_types] for more information on this abstract type. *)
and with_bounds_types

and 'd with_bounds =
  | No_with_bounds : ('l * 'r) with_bounds
  | With_bounds : with_bounds_types -> ('l * Allowance.disallowed) with_bounds

and 'layout jkind_base =
  | Layout of 'layout
  | Kconstr of
      Path.t * Jkind_types.Scannable_axes.t * Jkind_types.Kind_operator.t

and ('layout, 'd) base_and_axes =
  { base : 'layout jkind_base;
    mod_bounds : mod_bounds;
    with_bounds : 'd with_bounds
  }
  constraint 'd = 'l * 'r

and 'd jkind_const_desc = (Jkind_types.Layout.Const.t, 'd) base_and_axes
  constraint 'd = 'l * 'r
and jkind_const_desc_lr = (allowed * allowed) jkind_const_desc

and 'd jkind_desc = (Jkind_types.Sort.t Jkind_types.Layout.t, 'd) base_and_axes
  constraint 'd = 'l * 'r

and jkind_desc_packed = Pack_jkind_desc : ('l * 'r) jkind_desc -> jkind_desc_packed

and 'd jkind_quality =
  | Best : ('l * disallowed) jkind_quality
  | Not_best : ('l * 'r) jkind_quality

and 'd jkind =
  { jkind : 'd jkind_desc;
    annotation : Parsetree.jkind_annotation option;
    history : jkind_history;
    has_warned : bool;
    ran_out_of_fuel_during_normalize : bool;
    quality : 'd jkind_quality;
  }
  constraint 'd = 'l * 'r

and jkind_l = (allowed * disallowed) jkind
and jkind_r = (disallowed * allowed) jkind
and jkind_lr = (allowed * allowed) jkind
and jkind_packed = Pack_jkind : ('l * 'r) jkind -> jkind_packed

and jkind_declaration =
  {
    (* CR layouts: Though it's semantically correct to have a const jkind for
       the manifest, it's not obvious if this is the right choice from a
       performance perspective. See internal ticket 5719. *)
    jkind_manifest : jkind_const_desc_lr option;
    jkind_attributes : Parsetree.attributes;
    jkind_uid : Shape.Uid.t;
    jkind_loc : Location.t
  }

and law_declaration =
  {
    law_params : (Ident.t * type_expr) list;
    law_assumptions : Spec.expression list;
    law_conclusion : Spec.expression;
    law_attributes : Parsetree.attributes;
    law_uid : Shape.Uid.t;
    law_loc : Location.t
  }

module TransientTypeOps = struct
  type t = type_expr
  let compare t1 t2 = t1.id - t2.id
  let hash t = t.id
  let equal t1 t2 = t1 == t2
end

module TransientTypeHash = Hashtbl.Make(TransientTypeOps)

(* *)

module Uid = Shape.Uid

(* Maps of methods and instance variables *)

module MethSet = Misc.Stdlib.String.Set
module VarSet = Misc.Stdlib.String.Set

module Meths = Misc.Stdlib.String.Map
module Vars = Misc.Stdlib.String.Map

(* Value descriptions *)

type sort_or_unrepresentable =
  | Representable of Jkind_types.Sort.t
  | Unrepresentable

type value_kind =
    Val_reg of sort_or_unrepresentable  (* Regular value *)
  | Val_mut of Mode.With_regionality.Comonadic.lr * Jkind_types.Sort.t
                                        (* Mutable value *)
  | Val_prim of Primitive.description   (* Primitive *)
  | Val_ivar of mutable_flag * string   (* Instance variable (mutable ?) *)
  | Val_self of
      class_signature * self_meths * Ident.t Vars.t * string
                                        (* Self *)
  | Val_anc of class_signature * Ident.t Meths.t * string
                                        (* Ancestor *)

and self_meths =
  | Self_concrete of Ident.t Meths.t
  | Self_virtual of Ident.t Meths.t ref

and class_signature =
  { csig_self: type_expr;
    mutable csig_self_row: type_expr;
    mutable csig_vars: (mutable_flag * virtual_flag * type_expr) Vars.t;
    mutable csig_meths: (method_privacy * virtual_flag * type_expr) Meths.t; }

and method_privacy =
  | Mpublic
  | Mprivate of field_kind

(* Variance *)
(* Variance forms a product lattice of the following partial orders:
     0 <= may_pos <= pos
     0 <= may_weak <= may_neg <= neg
     0 <= inj
     0 <= may_noncontractive
   may_pos/may_neg mean possible positive/negative occurrences;
     thus, may_pos + may_neg = invariant
   Additionally, the following implications are valid
     pos => inj
     neg => inj
   Examples (all of which are also may_noncontractive):
     type 'a t        : may_pos + may_neg
     type +'a t       : may_pos
     type -'a t       : may_neg
     type +-'a t      : null (no occurrence of 'a assured)
     type !'a t       : may_pos + may_neg + inj
     type +!'a t      : may_pos + inj
     type -!'a t      : may_neg + inj
     type +-!'a t     : inj
     type 'a t = 'a   : pos
     type 'a t = 'a -> unit : neg
     type 'a t = ('a -> unit) -> unit : pos + may_weak
     type 'a t = A of (('a -> unit) -> unit) : pos
     type +'a p = ..  : may_pos + inj
     type 'a t = A    : inj
 *)

module Variance = struct
  type t = int
  type f =
    | May_pos | May_neg | May_weak | May_noncontractive
    | Inj | Pos | Neg | Inv
  let single = function
    | May_pos -> 1
    | May_neg -> 2 + 4
    | May_weak -> 4
    | May_noncontractive -> 8
    | Inj -> 16
    | Pos -> 32 + 16 + 1
    | Neg -> 64 + 16 + 4 + 2
    | Inv -> 127
  let union v1 v2 = v1 lor v2
  let inter v1 v2 = v1 land v2
  let subtract v1 v2 = v1 land (lnot v2)
  let subset v1 v2 = (v1 land v2 = v1)
  let eq (v1 : t) v2 = (v1 = v2)
  let set x v = union v (single x)
  let unset x v = subtract v (single x)
  let set_if b x v = if b then set x v else v
  let mem x = subset (single x)
  let null = 0
  let unknown = 15
  let full = single Inv
  let covariant = union (single Pos) (single May_noncontractive)
  let contravariant = union (single Neg) (single May_noncontractive)
  let swap f1 f2 v v' =
    set_if (mem f2 v) f1 (set_if (mem f1 v) f2 v')
  let conjugate v =
    let v' =
      inter v
        (union (single Inj)
           (union (single May_weak) (single May_noncontractive)))
    in
    swap Pos Neg v (swap May_pos May_neg v v')
  let contractive v = unset May_noncontractive v

  let contractive_if_rectypes_enabled vari =
    if !Clflags.recursive_types then contractive vari else vari

  let compose v1 v2 =
    if mem Inv v1 && mem Inj v2 then full else
    let mp =
      mem May_pos v1 && mem May_pos v2 || mem May_neg v1 && mem May_neg v2
    and mn =
      mem May_pos v1 && mem May_neg v2 || mem May_neg v1 && mem May_pos v2
    and mw = mem May_weak v1 && v2 <> null || v1 <> null && mem May_weak v2
    and mnc = mem May_noncontractive v1 && mem May_noncontractive v2
    and inj = mem Inj v1 && mem Inj v2
    and pos = mem Pos v1 && mem Pos v2 || mem Neg v1 && mem Neg v2
    and neg = mem Pos v1 && mem Neg v2 || mem Neg v1 && mem Pos v2 in
    List.fold_left (fun v (b,f) -> set_if b f v) null
      [mp, May_pos; mn, May_neg; mw, May_weak; mnc, May_noncontractive;
       inj, Inj; pos, Pos; neg, Neg]
  let strengthen v =
    if mem May_neg v then v else v land (unset May_weak full)
  let get_upper v = (mem May_pos v, mem May_neg v)
  let get_lower v = (mem Pos v, mem Neg v, mem Inj v)
  let is_null v = (v = null)
  let unknown_signature ~injective ~arity =
    let v = if injective then set Inj unknown else unknown in
    Misc.replicate_list v arity
end

module Separability = struct
  type t = Ind | Sep | Deepsep
  type signature = t list
  let eq (m1 : t) m2 = (m1 = m2)
  let rank = function
    | Ind -> 0
    | Sep -> 1
    | Deepsep -> 2
  let compare m1 m2 = compare (rank m1) (rank m2)
  let max m1 m2 = if rank m1 >= rank m2 then m1 else m2

  let print ppf = function
    | Ind -> Format.fprintf ppf "Ind"
    | Sep -> Format.fprintf ppf "Sep"
    | Deepsep -> Format.fprintf ppf "Deepsep"

  let print_signature ppf modes =
    let pp_sep ppf () = Format.fprintf ppf ",@," in
    Format.fprintf ppf "@[(%a)@]"
      (Format.pp_print_list ~pp_sep print) modes

  let default_signature ~arity =
    let default_mode = if Config.flat_float_array then Deepsep else Ind in
    Misc.replicate_list default_mode arity
end

(* Type definitions *)

type type_declaration =
  { type_params: type_expr list;
    type_arity: int;
    type_kind: type_decl_kind;
    type_jkind: jkind_l;
    type_ikind: constructor_ikind_entry;
    type_private: private_flag;
    type_manifest: type_expr option;
    type_variance: Variance.t list;
    type_separability: Separability.t list;
    type_is_newtype: bool;
    type_expansion_scope: int;
    type_loc: Location.t;
    type_attributes: Parsetree.attributes;
    type_unboxed_default: bool;
    type_uid: Uid.t;
    type_unboxed_version : type_declaration option;
 }

and type_decl_kind =
  (label_declaration, label_declaration, constructor_declaration) type_kind

and unsafe_mode_crossing =
  { unsafe_mod_bounds : mod_bounds
  ; unsafe_with_bounds : (allowed * disallowed) with_bounds
  }

and ('lbl, 'lbl_flat, 'cstr) type_kind =
    Type_abstract of type_origin
  | Type_record of
      'lbl list * record_representation * unsafe_mode_crossing option
  | Type_record_unboxed_product of
      'lbl_flat list *
      record_unboxed_product_representation *
      unsafe_mode_crossing option
  | Type_variant of
      'cstr list * variant_representation * unsafe_mode_crossing option
  | Type_open

and tag = Ordinary of {src_index: int;     (* Unique name (per type) *)
                       runtime_tag: int}   (* The runtime tag *)
        | Extension of Path.t
        | Null

and type_origin =
    Definition
  | Rec_check_regularity
  | Existential of string

and mixed_block_element =
  | Scannable of Jkind_types.Scannable_axes.t
  | Float64
  | Float32
  | Bits8
  | Bits16
  | Untagged_immediate
  | Bits32
  | Bits64
  | Vec128
  | Vec256
  | Vec512
  | Mask
  | Word
  | Product of mixed_product_shape
  | Void
  | Addressable of mixed_block_element

and mixed_product_shape = mixed_block_element array

and module_representation = Jkind_types.Sort.t array

and record_representation =
  | Record_unboxed
  | Record_inlined of tag * constructor_representation * variant_representation
  | Record_boxed
  | Record_float
  | Record_ufloat
  | Record_mixed of mixed_product_shape
  | Record_dummy of { represent_as_float_array : bool }
  | Record_undetermined
  | Record_variable of (Jkind_types.Sort.t * type_expr) array

and record_unboxed_product_representation =
  | Record_unboxed_product
  | Record_unboxed_product_undetermined
  | Record_unboxed_product_variable of Jkind_types.Sort.t array

and variant_representation =
  | Variant_unboxed
  | Variant_boxed of cstr_layout array
  | Variant_extensible
  | Variant_with_null

and cstr_layout =
  | Cstr_layout_known of
      { shape : constructor_representation;
        sorts : Jkind_types.Sort.Const.t array;
      }
  | Cstr_layout_undetermined

and constructor_representation =
  | Constructor_uniform_value
  | Constructor_mixed of mixed_product_shape
  | Constructor_immediate_all_void
  | Constructor_undetermined
  | Constructor_variable of (Jkind_types.Sort.t * type_expr) array

and label_declaration =
  {
    ld_id: Ident.t;
    ld_inherit: inherit_flag;
    ld_mutable: mutability;
    ld_modalities: Mode.Modality.Const.t;
    ld_type: type_expr;
    ld_sort: Jkind_types.Sort.Const.t option;
    ld_loc: Location.t;
    ld_attributes: Parsetree.attributes;
    ld_uid: Uid.t;
  }

and constructor_declaration =
  {
    cd_id: Ident.t;
    cd_args: constructor_arguments;
    cd_res: type_expr option;
    cd_loc: Location.t;
    cd_attributes: Parsetree.attributes;
    cd_uid: Uid.t;
  }

and constructor_argument =
  {
    ca_modalities: Mode.Modality.Const.t;
    ca_type: type_expr;
    ca_sort: Jkind_types.Sort.Const.t option;
    ca_loc: Location.t;
  }

and constructor_arguments =
  | Cstr_tuple of constructor_argument list
  | Cstr_record of label_declaration list

type extension_constructor =
  { ext_type_path: Path.t;
    ext_type_params: type_expr list;
    ext_args: constructor_arguments;
    ext_shape: constructor_representation;
    ext_constant: bool;
    ext_ret_type: type_expr option;
    ext_private: private_flag;
    ext_loc: Location.t;
    ext_attributes: Parsetree.attributes;
    ext_uid: Uid.t;
  }

and type_transparence =
    Type_public      (* unrestricted expansion *)
  | Type_new         (* "new" type *)
  | Type_private     (* private type *)

let tys_of_constr_args = function
  | Cstr_tuple tl -> List.map (fun ca -> ca.ca_type) tl
  | Cstr_record lbls -> List.map (fun l -> l.ld_type) lbls

(* Type expressions for the class language *)

type class_type =
    Cty_constr of Path.t * type_expr list * class_type
  | Cty_signature of class_signature
  | Cty_arrow of arg_label * type_expr * class_type

type class_declaration =
  { cty_params: type_expr list;
    mutable cty_type: class_type;
    cty_path: Path.t;
    cty_new: type_expr option;
    cty_variance: Variance.t list;
    cty_loc: Location.t;
    cty_attributes: Parsetree.attributes;
    cty_uid: Uid.t;
 }

type class_type_declaration =
  { clty_params: type_expr list;
    clty_type: class_type;
    clty_path: Path.t;
    clty_hash_type: type_declaration;
    clty_variance: Variance.t list;
    clty_loc: Location.t;
    clty_attributes: Parsetree.attributes;
    clty_uid: Uid.t;
  }

(* Type expressions for the module language *)

type visibility =
  | Exported
  | Hidden

type mentionability =
  | Mentionable
  | Unmentionable

type rec_status =
  Trec_not                   (* first in a nonrecursive group *)
| Trec_first                 (* first in a recursive group *)
| Trec_next                  (* not first in a recursive/nonrecursive group *)

type ext_status =
  Text_first                     (* first constructor of an extension *)
| Text_next                      (* not first constructor of an extension *)
| Text_exception                 (* an exception *)

type module_presence =
  | Mp_present
  | Mp_absent

module Aliasability = struct
  type t = Not_aliasable | Aliasable

  let aliasable b = if b then Aliasable else Not_aliasable

  let is_aliasable = function
    | Aliasable -> true
    | Not_aliasable -> false
end

module type Wrap = sig
  type 'a t
end

module Lpoly = struct
  type state =
    | Pending of Location.t
    | Determined of Jkind_types.Sort.var list

  type t = state ref

  let get_exn t = match !t with
    | Pending _ -> Misc.fatal_error "layout is pending generalization"
    | Determined l -> l

  let is_empty_exn t = List.is_empty @@ get_exn t

  let determined l = ref (Determined l)
  let pending ~loc = ref (Pending loc)

  let generalize ~on_determined ~on_to_generalize t =
    match !t with
    | Pending loc -> t := Determined (on_to_generalize loc)
    | Determined _ -> on_determined ()
end

module type Wrapped = sig
  type 'a wrapped

  type value_description =
    { val_type: type_expr wrapped;                (* Type of the value *)
      val_modalities : Mode.Modality.t;     (* Modalities on the value *)
      val_kind: value_kind;
      val_lpoly: Lpoly.t wrapped;
      val_loc: Location.t;
      val_zero_alloc: Zero_alloc.t;
      val_attributes: Parsetree.attributes;
      val_uid: Uid.t;
    }

  type module_type =
    Mty_ident of Path.t
  | Mty_signature of signature
  | Mty_functor of functor_parameter * module_type * Mode.With_locality.lr
                   * Mode.Staticity.Const.t
      (* [Mode.Staticity.Const.t] is [Static] for template functors. *)
  | Mty_alias of Path.t
  | Mty_strengthen of module_type * Path.t * Aliasability.t
      (* See comments about the aliasability of strengthening in mtype.ml *)
  | Mty_for_hole

  and functor_parameter =
  | Unit
  | Named of Ident.t option * module_type * Mode.With_locality.lr

  and signature = signature_item list wrapped

  and persistent_signature = signature * Mode.With_regionality.l

  and signature_item =
    Sig_value of Ident.t * value_description * visibility
  | Sig_type of Ident.t * type_declaration * rec_status * visibility
  | Sig_typext of Ident.t * extension_constructor * ext_status * visibility
  | Sig_module of
      Ident.t * module_presence * module_declaration * rec_status * visibility
      * mentionability
  | Sig_modtype of Ident.t * modtype_declaration * visibility
  | Sig_class of Ident.t * class_declaration * rec_status * visibility
  | Sig_class_type of Ident.t * class_type_declaration * rec_status * visibility
  | Sig_jkind of Ident.t * jkind_declaration * visibility
  | Sig_law of Ident.t * law_declaration * visibility

  and module_declaration =
  {
    md_type: module_type;
    md_modalities: Mode.Modality.t;
    md_attributes: Parsetree.attributes;
    md_loc: Location.t;
    md_uid: Uid.t;
  }

  and modtype_declaration =
  {
    mtd_type: module_type option;  (* Note: abstract *)
    mtd_attributes: Parsetree.attributes;
    mtd_loc: Location.t;
    mtd_uid: Uid.t;
  }

  type signature_item_sort =
    | Fixed of Jkind_types.Sort.t
    | Unknown of Ident.t * value_description
    | Absent_at_runtime

  val sort_of_signature_item : signature_item -> signature_item_sort

  val expect_fixed_representation :
    signature_item list -> Jkind_types.Sort.t array
end

module Make_wrapped(Wrap : Wrap) = struct
  (* Avoid repeating everything in Wrapped *)
  module rec M : Wrapped with type 'a wrapped = 'a Wrap.t = M
  include M

  let sort_of_signature_item = function
    | Sig_value(id, decl, _) ->
      begin match decl.val_kind with
      | Val_reg Unrepresentable -> Unknown (id, decl)
      | Val_reg (Representable sort) -> Fixed sort
      | Val_ivar _ ->
        Fixed Jkind_types.Sort.(of_const Const.for_instance_var)
      | Val_self _ | Val_anc _ ->
        Fixed Jkind_types.Sort.(of_const Const.for_object)
      | Val_prim _ ->
        Absent_at_runtime (* Primitives are not stored in modules *)
      | Val_mut _ ->
        Misc.fatal_error "Mutable variable found at the structure level"
      end
    | Sig_typext _ ->
      Fixed Jkind_types.Sort.(of_const Const.for_type_extension)
    | Sig_module(_, pres, _, _, _, _) ->
      begin match pres with
      | Mp_present ->
        Fixed Jkind_types.Sort.(of_const Const.for_module)
      | Mp_absent -> Absent_at_runtime
      end
    | Sig_class _ ->
        Fixed Jkind_types.Sort.(of_const Const.for_class)
    | Sig_type _ | Sig_modtype _ | Sig_class_type _ | Sig_jkind _
    | Sig_law _ ->
      Absent_at_runtime

  let expect_fixed_representation items =
    List.filter_map
      (fun item ->
         match sort_of_signature_item item with
         | Fixed sort -> Some sort
         | Absent_at_runtime -> None
         | Unknown _ -> Misc.fatal_error "unrepresentable signature item")
      items
    |> Array.of_list
end

module Map_wrapped(From : Wrapped)(To : Wrapped) = struct
  open From
  type mapper =
    {
      map_signature: mapper -> signature -> To.signature;
      map_type_expr: mapper -> type_expr wrapped -> type_expr To.wrapped;
      map_value_description:
        mapper -> value_description -> To.value_description;
    }

  let signature m = m.map_signature m

  let rec module_type m = function
    | Mty_ident p -> To.Mty_ident p
    | Mty_alias p -> To.Mty_alias p
    | Mty_functor (parm,mty,mm,st) ->
        To.Mty_functor (functor_parameter m parm, module_type m mty, mm, st)
    | Mty_signature sg -> To.Mty_signature (signature m sg)
    | Mty_for_hole -> To.Mty_for_hole
    | Mty_strengthen (mty,p,aliasable) ->
        To.Mty_strengthen (module_type m mty, p, aliasable)

  and functor_parameter m = function
      | Unit -> To.Unit
      | Named (id, mty, mm) -> To.Named (id, module_type m mty, mm)

  let value_description m vd = m.map_value_description m vd

  let module_declaration m {md_type; md_modalities; md_attributes;
    md_loc; md_uid} =
    To.{
      md_type = module_type m md_type;
      md_modalities;
      md_attributes;
      md_loc;
      md_uid;
    }

  let modtype_declaration m {mtd_type; mtd_attributes; mtd_loc; mtd_uid} =
    To.{
      mtd_type = Option.map (module_type m) mtd_type;
      mtd_attributes;
      mtd_loc;
      mtd_uid;
    }

  let signature_item m = function
    | Sig_value (id,vd,vis) ->
        To.Sig_value (id, value_description m vd, vis)
    | Sig_type (id,td,rs,vis) ->
        To.Sig_type (id,td,rs,vis)
    | Sig_module (id,pres,md,rs,vis,ment) ->
        To.Sig_module (id, pres, module_declaration m md, rs, vis, ment)
    | Sig_modtype (id,mtd,vis) ->
        To.Sig_modtype (id, modtype_declaration m mtd, vis)
    | Sig_typext (id,ec,es,vis) ->
        To.Sig_typext (id,ec,es,vis)
    | Sig_class (id,cd,rs,vis) ->
        To.Sig_class (id,cd,rs,vis)
    | Sig_class_type (id,ctd,rs,vis) ->
        To.Sig_class_type (id,ctd,rs,vis)
    | Sig_jkind (id,jkd,vis) ->
        To.Sig_jkind (id,jkd,vis)
    | Sig_law (id,ld,vis) ->
        To.Sig_law (id,ld,vis)
end

include Make_wrapped(struct type 'a t = 'a end)

let equal_tag t1 t2 =
  match (t1, t2) with
  | Ordinary {src_index=i1}, Ordinary {src_index=i2} ->
    i2 = i1 (* If i1 = i2, the runtime_tags will also be equal *)
  | Extension path1, Extension path2 -> Path.same path1 path2
  | Null, Null -> true
  | (Ordinary _ | Extension _ | Null), _ -> false

let compare_tag t1 t2 =
  match (t1, t2) with
  | Ordinary {src_index=i1}, Ordinary {src_index=i2} ->
    Int.compare i1 i2
  | Extension path1, Extension path2 -> Path.compare path1 path2
  | Null, Null -> 0
  | Ordinary _, (Extension _ | Null) -> -1
  | (Extension _ | Null), Ordinary _ -> 1
  | Extension _, Null -> -1
  | Null, Extension _ -> 1

let rec equal_mixed_block_element_up_to_scannable_axes e1 e2 =
  match e1, e2 with
  | Scannable _, Scannable _
  | Float64, Float64 | Float32, Float32
  | Word, Word | Untagged_immediate, Untagged_immediate
  | Bits8, Bits8 | Bits16, Bits16
  | Bits32, Bits32 | Bits64, Bits64
  | Vec128, Vec128 | Vec256, Vec256 | Vec512, Vec512
  | Mask, Mask
  | Void, Void
    -> true
  | Product es1, Product es2
    -> Misc.Stdlib.Array.equal
         equal_mixed_block_element_up_to_scannable_axes es1 es2
  | Addressable e1, Addressable e2
    -> equal_mixed_block_element_up_to_scannable_axes e1 e2
  | ( Scannable _ | Float64 | Float32 | Word | Untagged_immediate
    | Bits8 | Bits16 | Bits32 | Bits64 | Vec128 | Vec256 | Vec512 | Mask
    | Product _ | Void | Addressable _ ), _
    -> false

let rec compare_mixed_block_element e1 e2 =
  match e1, e2 with
  | Scannable sa1, Scannable sa2 -> (
    match Jkind_types.Scannable_axes.less_or_equal sa1 sa2 with
    | Less -> -1
    | Equal -> 0
    | Not_le -> 1)
  | Float64, Float64 | Float32, Float32
  | Word, Word | Untagged_immediate, Untagged_immediate
  | Bits8, Bits8 | Bits16, Bits16 | Bits32, Bits32 | Bits64, Bits64
  | Vec128, Vec128 | Vec256, Vec256 | Vec512, Vec512
  | Mask, Mask
  | Void, Void
    -> 0
  | Product es1, Product es2
    -> Misc.Stdlib.Array.compare compare_mixed_block_element es1 es2
  | Addressable e1, Addressable e2 -> compare_mixed_block_element e1 e2
  | Scannable _, _ -> -1
  | _, Scannable _ -> 1
  | Float64, _ -> -1
  | _, Float64 -> 1
  | Float32, _ -> -1
  | _, Float32 -> 1
  | Word, _ -> -1
  | _, Word -> 1
  | Untagged_immediate, _ -> -1
  | _, Untagged_immediate -> 1
  | Bits8, _ -> -1
  | _, Bits8 -> 1
  | Bits16, _ -> -1
  | _, Bits16 -> 1
  | Bits32, _ -> -1
  | _, Bits32 -> 1
  | Bits64, _ -> -1
  | _, Bits64 -> 1
  | Vec128, _ -> -1
  | _, Vec128 -> 1
  | Vec256, _ -> -1
  | _, Vec256 -> 1
  | Vec512, _ -> -1
  | _, Vec512 -> 1
  | Mask, _ -> -1
  | _, Mask -> 1
  | Void, _ -> -1
  | _, Void -> 1
  | Product _, Addressable _ -> -1
  | Addressable _, Product _ -> 1

let equal_mixed_product_shape_up_to_scannable_axes r1 r2 = r1 == r2 ||
  Misc.Stdlib.Array.equal equal_mixed_block_element_up_to_scannable_axes r1 r2

let equal_constructor_representation_up_to_scannable_axes r1 r2 = r1 == r2 ||
  match r1, r2 with
  | Constructor_uniform_value, Constructor_uniform_value -> true
  | Constructor_mixed mx1, Constructor_mixed mx2 ->
      equal_mixed_product_shape_up_to_scannable_axes mx1 mx2
  | Constructor_immediate_all_void, Constructor_immediate_all_void -> true
  | Constructor_undetermined, Constructor_undetermined -> true
  (* [Constructor_variable] only appears in the typedtree, never in a decl. *)
  | Constructor_variable _, _ | _, Constructor_variable _ ->
      Misc.fatal_error
        "equal_constructor_representation_up_to_scannable_axes: variable \
         representation"
  | (Constructor_mixed _ | Constructor_uniform_value
    | Constructor_immediate_all_void | Constructor_undetermined), _
    -> false

let equal_variant_representation_up_to_scannable_axes r1 r2 = r1 == r2 ||
  match r1, r2 with
  | Variant_unboxed, Variant_unboxed ->
      true
  | Variant_boxed layouts1, Variant_boxed layouts2 ->
      Misc.Stdlib.Array.equal
        (fun l1 l2 -> match l1, l2 with
           | Cstr_layout_undetermined, Cstr_layout_undetermined -> true
           | Cstr_layout_known { shape = s1; sorts = ss1 },
             Cstr_layout_known { shape = s2; sorts = ss2 } ->
             equal_constructor_representation_up_to_scannable_axes s1 s2
             && Misc.Stdlib.Array.equal Jkind_types.Sort.Const.equal ss1 ss2
           | (Cstr_layout_known _ | Cstr_layout_undetermined), _ -> false)
        layouts1
        layouts2
  | Variant_extensible, Variant_extensible ->
      true
  | Variant_with_null, Variant_with_null -> true
  | (Variant_unboxed | Variant_boxed _ | Variant_extensible | Variant_with_null), _ ->
      false

let equal_record_representation_up_to_scannable_axes r1 r2 = match r1, r2 with
  | Record_unboxed, Record_unboxed ->
      true
  | Record_inlined (tag1, cr1, vr1), Record_inlined (tag2, cr2, vr2) ->
      equal_tag tag1 tag2 &&
        equal_constructor_representation_up_to_scannable_axes cr1 cr2 &&
        equal_variant_representation_up_to_scannable_axes vr1 vr2
  | Record_boxed, Record_boxed ->
      true
  | Record_float, Record_float ->
      true
  | Record_ufloat, Record_ufloat ->
      true
  | Record_mixed mx1, Record_mixed mx2 ->
      equal_mixed_product_shape_up_to_scannable_axes mx1 mx2
  | Record_dummy { represent_as_float_array = a1 },
    Record_dummy { represent_as_float_array = a2 } ->
      Bool.equal a1 a2
  | Record_undetermined, Record_undetermined -> true
  (* [Record_variable] only appears in the typedtree, never in a decl. *)
  | Record_variable _, _ | _, Record_variable _ ->
      Misc.fatal_error
        "equal_record_representation_up_to_scannable_axes: variable \
         representation"
  | (Record_unboxed | Record_inlined _ | Record_boxed | Record_float
    | Record_ufloat | Record_mixed _ | Record_dummy _ | Record_undetermined),
    _ ->
      false

let equal_record_unboxed_product_representation_up_to_scannable_axes r1 r2 =
  match r1, r2 with
  | Record_unboxed_product, Record_unboxed_product
  | Record_unboxed_product_undetermined, Record_unboxed_product_undetermined
    -> true
  (* [Record_unboxed_product_variable] only appears in the typedtree, never in
     a decl. *)
  | Record_unboxed_product_variable _, _
  | _, Record_unboxed_product_variable _ ->
      Misc.fatal_error
        "equal_record_unboxed_product_representation_up_to_scannable_axes: \
         variable representation"
  | (Record_unboxed_product | Record_unboxed_product_undetermined), _ -> false

let cstr_layout_is_constant (layout : cstr_layout) =
  match layout with
  | Cstr_layout_known { shape = Constructor_immediate_all_void; _ } -> true
  | Cstr_layout_known
      { shape = Constructor_uniform_value | Constructor_mixed _
              | Constructor_undetermined | Constructor_variable _;
        sorts } ->
    Array.length sorts = 0
  | Cstr_layout_undetermined -> false

let mixed_block_element_of_base (base : Jkind_types.Sort.base) scannable_axes
    : mixed_block_element =
  match base with
  | Scannable -> Scannable scannable_axes
  | Bits8 -> Bits8
  | Bits16 -> Bits16
  | Bits32 -> Bits32
  | Bits64 -> Bits64
  | Float32 -> Float32
  | Float64 -> Float64
  | Untagged_immediate -> Untagged_immediate
  | Vec128 -> Vec128
  | Vec256 -> Vec256
  | Vec512 -> Vec512
  | Mask -> Mask
  | Word -> Word
  | Void -> Void

let rec is_addressable_element = function
  | Scannable _ | Bits64 | Word | Vec128 | Vec256 | Vec512 | Mask -> true
  | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Untagged_immediate | Void ->
    false
  | Product elts -> Array.for_all is_addressable_element elts
  | Addressable _ -> true

(* The scannable axes in the resulting [mixed_block_element] are always [max] *)
let rec mixed_block_element_of_const_sort (sort : Jkind_types.Sort.Const.t) =
  match sort with
  (* CR layouts-scannable: since sorts do not store scannable axis information,
     we are forced to default to max. It would be good to store the scannable
     axis information, but doing so takes a sizable refactor. See the comment
     on [Sort] in [jkind_intf.ml] *)
  | Base base ->
    mixed_block_element_of_base base Jkind_types.Scannable_axes.max
  | Product sorts ->
    Product (Array.map mixed_block_element_of_const_sort (Array.of_list sorts))
  | Addressable sort ->
    Addressable (mixed_block_element_of_const_sort sort)
  | Univar _ -> Misc.fatal_error "mixed_block_element_of_const_sort: Univar"
  | Genvar _ -> Misc.fatal_error "mixed_block_element_of_const_sort: Genvar"

let rec mixed_block_element_of_const_layout
    (layout : Jkind_types.Layout.Const.t) =
  match layout with
  | Any _ | Genvar _ -> None
  | Base (base, sa) -> Some (mixed_block_element_of_base base sa)
  | Box (_, sa) -> Some (Scannable sa)
  | Product ls ->
    Misc.Stdlib.Array.all_somes
      (Misc.Stdlib.Array.of_list_map mixed_block_element_of_const_layout ls)
    |> Option.map (fun elts -> Product elts)
  | Addressable layout ->
    Option.map (fun elt -> Addressable elt)
      (mixed_block_element_of_const_layout layout)
  | Univar _ -> Misc.fatal_error "mixed_block_element_of_const_layout: Univar"

let rec is_scannable_element = function
  | Scannable _ -> true
  | Addressable elt -> is_scannable_element elt
  | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64 | Vec128 | Vec256
  | Vec512 | Mask | Word | Untagged_immediate | Void | Product _ ->
    false

let record_might_use_box_primitives lbls rep =
  match rep, lbls with
  | Record_mixed [| elt |], _ -> not (is_addressable_element elt)
  | ( Record_dummy _ | Record_undetermined | Record_variable _ ),
    [{ ld_inherit = Inherited; _ }] ->
    true
  | ( Record_mixed _ | Record_dummy _ | Record_undetermined | Record_variable _
    | Record_unboxed | Record_inlined _ | Record_boxed | Record_float
    | Record_ufloat ),
    _ ->
    false

let dummy_constructor_representation = Constructor_mixed [| Float32 |]

let inherit_kind_operator : inherit_flag -> Jkind_types.Kind_operator.t =
  function
  | Not_inherited -> Addressable
  | Inherited -> Id

let field_kind_operator ld = inherit_kind_operator ld.ld_inherit

let find_unboxed_type decl =
  match decl.type_kind with
    Type_record_unboxed_product
      ([{ld_type = arg; ld_modalities = ms; ld_mutable = mut; _ } as ld],
       (Record_unboxed_product | Record_unboxed_product_undetermined), _) ->
    Some (arg, ms, mut, field_kind_operator ld)
  | Type_record
      ([{ld_type = arg; ld_modalities = ms; ld_mutable = mut; _}],
       Record_unboxed, _)
  | Type_record
      ([{ld_type = arg; ld_modalities = ms; ld_mutable = mut; _ }],
       Record_inlined (_, _, Variant_unboxed), _)
  | Type_variant
      ([{cd_args =
           Cstr_record
             [{ld_type = arg; ld_modalities = ms; ld_mutable = mut; _}];
         _}],
       Variant_unboxed, _) ->
    Some (arg, ms, mut, Jkind_types.Kind_operator.Id)
  | Type_variant
      ([{cd_args = Cstr_tuple [{ca_type = arg; ca_modalities = ms; _}]; _}],
       Variant_unboxed, _) ->
    Some (arg, ms, Immutable, Jkind_types.Kind_operator.Id)
  | Type_record (_, ( Record_inlined _ | Record_unboxed
                    | Record_boxed | Record_float | Record_ufloat
                    | Record_mixed _ | Record_dummy _ | Record_undetermined
                    | Record_variable _), _)
  | Type_record_unboxed_product
      (_, (Record_unboxed_product | Record_unboxed_product_undetermined
          | Record_unboxed_product_variable _), _)
  | Type_variant (_, ( Variant_boxed _ | Variant_unboxed
                     | Variant_extensible | Variant_with_null), _)
  | Type_abstract _ | Type_open ->
    None

let item_visibility = function
  | Sig_value (_, _, vis)
  | Sig_type (_, _, _, vis)
  | Sig_typext (_, _, _, vis)
  | Sig_module (_, _, _, _, vis, _)
  | Sig_modtype (_, _, vis)
  | Sig_class (_, _, _, vis)
  | Sig_class_type (_, _, _, vis)
  | Sig_jkind (_, _, vis)
  | Sig_law (_, _, vis) -> vis

let item_mentionability = function
  | Sig_module (_, _, _, _, _, ment) -> ment
  | Sig_value _ | Sig_type _ | Sig_typext _ | Sig_modtype _ | Sig_class _
  | Sig_class_type _ | Sig_jkind _ | Sig_law _ -> Mentionable

let rec bound_value_identifiers = function
    [] -> []
  | Sig_value(id, {val_kind = Val_reg _}, _) :: rem ->
      id :: bound_value_identifiers rem
  | Sig_typext(id, _, _, _) :: rem -> id :: bound_value_identifiers rem
  | Sig_module(id, Mp_present, _, _, _, _) :: rem ->
      id :: bound_value_identifiers rem
  | Sig_class(id, _, _, _) :: rem -> id :: bound_value_identifiers rem
  | _ :: rem -> bound_value_identifiers rem

let signature_item_id = function
  | Sig_value (id, _, _)
  | Sig_type (id, _, _, _)
  | Sig_typext (id, _, _, _)
  | Sig_module (id, _, _, _, _, _)
  | Sig_modtype (id, _, _)
  | Sig_class (id, _, _, _)
  | Sig_class_type (id, _, _, _)
  | Sig_jkind (id, _, _)
  | Sig_law (id, _, _)
    -> id

type arg_signature = {
  arg_param : Global_module.Parameter_name.t;
  arg_block_idx : int;
}

let rec mixed_block_element_to_string = function
  | Scannable _ -> "Scannable"
  | Float32 -> "Float32"
  | Float64 -> "Float64"
  | Bits8 -> "Bits8"
  | Bits16 -> "Bits16"
  | Bits32 -> "Bits32"
  | Bits64 -> "Bits64"
  | Vec128 -> "Vec128"
  | Vec256 -> "Vec256"
  | Vec512 -> "Vec512"
  | Mask -> "Mask"
  | Word -> "Word"
  | Untagged_immediate -> "Untagged_immediate"
  | Product es ->
    "Product ["
    ^ (String.concat ", "
         (Array.to_list (Array.map mixed_block_element_to_string es)))
    ^ "]"
  | Void -> "Void"
  | Addressable e -> "Addressable (" ^ mixed_block_element_to_string e ^ ")"

let rec mixed_block_element_to_lowercase_string = function
  | Scannable _ -> "scannable"
  | Float32 -> "float32"
  | Float64 -> "float64"
  | Bits8 -> "bits8"
  | Bits16 -> "bits16"
  | Bits32 -> "bits32"
  | Bits64 -> "bits64"
  | Vec128 -> "vec128"
  | Vec256 -> "vec256"
  | Vec512 -> "vec512"
  | Mask -> "mask"
  | Word -> "word"
  | Untagged_immediate -> "untagged_immediate"
  | Product es ->
    "product ["
    ^ (String.concat ", "
         (Array.to_list (Array.map mixed_block_element_to_string es)))
    ^ "]"
  | Void -> "void"
  | Addressable e ->
    mixed_block_element_to_lowercase_string e ^ " addressable"

(**** Definitions for backtracking ****)

type change =
    Ctype : type_expr * type_desc -> change
  | Ccompress : type_expr * type_desc * type_desc -> change
  | Clevel : type_expr * int -> change
  | Cscope : type_expr * int -> change
  | Cname :
      (Path.t * type_expr list) option ref * (Path.t * type_expr list) option -> change
  | Crow : [`none|`some] row_field_gen ref -> change
  | Ckind : [`var] field_kind_gen -> change
  | Ccommu : [`var] commutable_gen -> change
  | Cuniv : type_expr option ref * type_expr option -> change
  | Cmodes : Mode.changes -> change
  | Cfun of (unit -> unit)
  | Csort : Jkind_types.Sort.Change.t -> change
  | Czero_alloc : Zero_alloc.Change.t -> change

type changes =
    Change of change * changes ref
  | Unchanged
  | Invalid

open Local_store

let trail = s_table ref Unchanged

let log_change ch =
  let r' = ref Unchanged in
  !trail := Change (ch, r');
  trail := r'

let () =
  Mode.set_append_changes (fun changes -> log_change (Cmodes !changes));
  Jkind_types.Sort.set_log (fun change -> log_change (Csort change));
  Zero_alloc.set_log (fun change -> log_change (Czero_alloc change))

(* constructor and accessors for [field_kind] *)

 type field_kind_view =
     Fprivate
   | Fpublic
   | Fabsent

 let rec field_kind_internal_repr : field_kind -> field_kind = function
   | FKvar {field_kind = FKvar _ | FKpublic | FKabsent as fk} ->
       field_kind_internal_repr fk
   | kind -> kind

 let field_kind_repr fk =
   match field_kind_internal_repr fk with
   | FKvar _ -> Fprivate
   | FKpublic -> Fpublic
   | FKabsent -> Fabsent

 let field_public = FKpublic
 let field_absent = FKabsent
 let field_private () = FKvar {field_kind=FKprivate}

(* Constructor and accessors for [commutable] *)

let rec is_commu_ok : type a. a commutable_gen -> bool = function
  | Cvar {commu} -> is_commu_ok commu
  | Cunknown -> false
  | Cok -> true

let commu_ok = Cok
let commu_var () = Cvar {commu=Cunknown}

(**** Representative of a type ****)

let rec repr_link (t : type_expr) d : type_expr -> type_expr =
 function
   {desc = Tlink t' as d'} ->
     repr_link t d' t'
 | {desc = Tfield (_, k, _, t') as d'}
   when field_kind_internal_repr k = FKabsent ->
     repr_link t d' t'
 | t' ->
     log_change (Ccompress (t, t.desc, d));
     t.desc <- d;
     t'

let repr_link1 t = function
   {desc = Tlink t' as d'} ->
     repr_link t d' t'
 | {desc = Tfield (_, k, _, t') as d'}
   when field_kind_internal_repr k = FKabsent ->
     repr_link t d' t'
 | t' -> t'

let repr t =
  match t.desc with
   Tlink t' ->
     repr_link1 t t'
 | Tfield (_, k, _, t') when field_kind_internal_repr k = FKabsent ->
     repr_link1 t t'
 | _ -> t


(* scope_field and marks *)

let scope_mask = (1 lsl 27) - 1
let marks_mask = (-1) lxor scope_mask
let () = assert (Ident.highest_scope land marks_mask = 0)

type type_mark =
  | Mark of {mark: int; mutable marked: type_expr list}
  | Hash of {visited: unit TransientTypeHash.t}
let type_marks =
  (* All the bits in marks_mask *)
  List.init (Sys.int_size - 27) (fun x -> 1 lsl (x + 27))
let available_marks = Local_store.s_ref type_marks
let with_type_mark f =
  match !available_marks with
  | mark :: rem as old ->
      available_marks := rem;
      let mk = Mark {mark; marked = []} in
      Misc.try_finally (fun () -> f mk) ~always: begin fun () ->
        available_marks := old;
        match mk with
        | Mark {marked} ->
            (* unmark marked type nodes *)
            List.iter
              (fun ty -> ty.scope <- ty.scope land ((-1) lxor mark))
              marked
        | Hash _ -> ()
      end
  | [] ->
      (* When marks are exhausted, fall back to using a hash table *)
      f (Hash {visited = TransientTypeHash.create 1})

(* getters for type_expr *)

let get_desc t = (repr t).desc
let get_level t = (repr t).level
let get_scope t = (repr t).scope land scope_mask
let get_id t = (repr t).id
let not_marked_node mark t =
  match mark with
  | Mark {mark} -> (repr t).scope land mark = 0
  | Hash {visited} -> not (TransientTypeHash.mem visited (repr t))

let marked_node mark t = not (not_marked_node mark t)

(* transient type_expr *)

module Transient_expr = struct
  let create desc ~level ~scope ~id = {desc; level; scope; id}
  let set_desc ty d = ty.desc <- d
  let set_stub_desc ty d =
    (match ty.desc with
    | Tvar {name = None; _} -> ()
    | _ -> assert false);
    ty.desc <- d
  let set_level ty lv = ty.level <- lv
  let set_var_jkind ty jkind' =
    match ty.desc with
    | Tvar { name; _ } ->
      set_desc ty (Tvar { name; jkind = jkind' })
    | _ -> Misc.fatal_error "set_var_jkind called on non-Tvar"
  let set_jkind ty jkind' =
    match ty.desc with
    | Tvar { name; _ } ->
      set_desc ty (Tvar { name; jkind = jkind' })
    | Tunivar { name; _ } ->
      set_desc ty (Tunivar { name; jkind = jkind' })
    | Tof_kind _ ->
      set_desc ty (Tof_kind jkind')
    | _ -> Misc.fatal_error "set_jkind called on non-Tvar/Tunivar/Tof_kind"
  let get_scope ty = ty.scope land scope_mask
  let get_marks ty = ty.scope lsr 27
  let set_scope ty sc =
    if (sc land marks_mask <> 0) then
      invalid_arg "Types.Transient_expr.set_scope";
    ty.scope <- (ty.scope land marks_mask) lor sc
  let try_mark_node mark ty =
    match mark with
    | Mark ({mark} as mk) ->
        (ty.scope land mark = 0) && (* mark type node when not marked *)
        (ty.scope <- ty.scope lor mark; mk.marked <- ty :: mk.marked; true)
    | Hash {visited} ->
        not (TransientTypeHash.mem visited ty) &&
        (TransientTypeHash.add visited ty (); true)
  let coerce ty = ty
  let repr = repr
  let type_expr ty = ty
end

(* setting marks *)
let try_mark_node mark t = Transient_expr.try_mark_node mark (repr t)
let mark_node mark t = ignore (try_mark_node mark t)

(* Comparison for [type_expr]; cannot be used for functors *)

let eq_type t1 t2 = t1 == t2 || repr t1 == repr t2
let compare_type t1 t2 = compare (get_id t1) (get_id t2)

(* with-bounds *)

(* Compare types roughly semantically, to allow best-effort deduplication of the types
   inside of with-bounds.

   This function might compare two types as inequal that are actually equal, but should
   /never/ compare two types as equal that are not semantically equal. It may go without
   saying but it also needs to expose a total order.

   Someday, it's probably desirable to merge this, and make it compatible, with
   [Ctype.eqtype], though that seems quite hard.
*)
(* CR layouts v2.8: this will likely loop infinitely on rectypes. Internal
   ticket 5086. *)
(* CR layouts v2.8: this whole approach is probably /quite/ wrong, since
   type_expr is fundamentally mutable, and using mutable things in the keys of
   maps is a recipe for disaster. We haven't found a way that this can break
   /yet/, but it is likely that one exists. We should rethink this whole
   approach soon. Internal ticket 5086. *)
let best_effort_compare_type_expr te1 te2 =
  let max_depth = 50 in
  let rank_by_id ty =
    (* This negation is important! We want all these types to compare strictly /less/
       than the structural ones - the easiest way to make that happen is to make the
       id negative, and ensure the ranks of all the other variants are positive *)
    -ty.id
  in
  let rec aux depth te1 te2 =
    if te1 == te2 || repr te1 == repr te2 then 0
    else if depth >= max_depth
    then (rank_by_id te1) - (rank_by_id te2)
    else
      let rank ty =
        match get_desc ty with
        (* Types which must be compared by id *)
        | Tvar _
        | Tunivar _
        | Tobject (_, _)
        | Tfield (_, _, _, _)
        | Tnil
        | Tvariant _
        | Tpackage _
        | Tarrow (_, _, _, _)
        | Tquote _
        | Tsplice _
        | Tquote_eval _
        | Tbox _
        (* CR layouts v2.8: we can actually see Tsubst here in certain cases, eg during
           [Ctype.copy] when copying the types inside of with_bounds. We also can't
           compare Tsubst structurally, because the Tsubsts that are created in
           Ctype.copy are cyclic (?). So the best we can do here is compare by id.
           this is almost definitely wrong, primarily because of the mutability - we
           should fix that. Internal ticket 5086. *)
        | Tsubst (_, _)
          -> rank_by_id ty
        (* Types which we know how to compare structurally*)
        | Ttuple _ -> 2
        | Tunboxed_tuple _ -> 3
        | Tconstr (_, _, _) -> 5
        | Tmod (_, _) -> 6
        | Tpoly (_, _) -> 7
        | Tof_kind _ -> 8
        | Trepr (_, _) -> 9
        (* Types we should never see *)
        | Tlink _ -> Misc.fatal_error "Tlink encountered in With_bounds_types"
      in
      match get_desc te1, get_desc te2 with
      | Ttuple elts1, Ttuple elts2
      | Tunboxed_tuple elts1, Tunboxed_tuple elts2 ->
        List.compare
          (fun (l1, te1) (l2, te2) ->
             let l = Option.compare String.compare l1 l2 in
             if l = 0 then aux (depth + 1) te1 te2 else l
          )
          elts1
          elts2
      | Tconstr (p1, args1, _), Tconstr (p2, args2, _) ->
        let p = Path.compare p1 p2 in
        if p = 0
        then List.compare (aux (depth + 1)) args1 args2
        else p
      | Tmod (t1, mod_bounds1), Tmod (t2, mod_bounds2) ->
        let c = aux (depth + 1) t1 t2 in
        if c = 0 then Stdlib.compare mod_bounds1 mod_bounds2 else c
      | Tpoly (t1, ts1), Tpoly (t2, ts2) ->
        (* NOTE: this is mostly broken according to the semantics of type_expr, but probably
           fine for the particular "best-effort" comparison we want. *)
        List.compare (aux (depth + 1)) (t1 :: ts1) (t2 :: ts2)
      | Trepr (t1, sort_vars1), Trepr (t2, sort_vars2) ->
        (* Compare by establishing correspondence between univars and comparing
           the inner types with that correspondence. *)
        (match List.combine sort_vars1 sort_vars2 with
         | exception Invalid_argument _ ->
           Int.compare (List.length sort_vars1) (List.length sort_vars2)
         | pairs ->
           Jkind_types.Sort.enter_repr pairs (fun () -> aux (depth + 1) t1 t2))
      | _, _ -> rank te1 - rank te2
  in
  aux 0 te1 te2

(* A map from [type_expr] to [With_bounds_type_info.t], specifically defined with a
   (best-effort) semantic comparison function on types to be used in the with-bounds of a
   jkind.

   This module is defined internally to be equal (via two uses of [Obj.magic]) to the
   abstract type [with_bound_types] to break the circular dependency between with-bounds
   and type_expr. The alternative to this approach would be mutually recursive modules,
   but this approach creates a smaller diff with upstream and makes rebasing easier.
*)
module With_bounds_types : sig
  (* Note that only the initially needed bits of [Stdlib.Map.S] are exposed here; feel
     free to expose more functions if you need them! *)
  type t = with_bounds_types
  type info := With_bounds_type_info.t

  val empty : t
  val is_empty : t -> bool
  val to_seq : t -> (type_expr * info) Seq.t
  val of_list : (type_expr * info) list -> t
  val of_seq : (type_expr * info) Seq.t -> t
  val singleton : type_expr -> info -> t
  val map : (info -> info) -> t -> t
  val map_with_key : (type_expr -> info -> type_expr * info) -> t -> t
  val merge
    : (type_expr -> info option -> info option -> info option) ->
    t -> t -> t
  val update : type_expr -> (info option -> info option) -> t -> t
  val find_opt : type_expr -> t -> info option
  val for_all : (type_expr -> info -> bool) -> t -> bool
end = struct
  module M = Map.Make(struct
      (* CR layouts v2.8: A [Map] with mutable values (of which [type_expr] is
         one) as keys is deeply problematic. And in fact we never actually use
         this map structure for anything other than deduplication (indeed we
         can't, because of its best-effort nature). Instead of this structure,
         we should store the types inside of with-bounds as a (morally
         immutable) array, and write a [deduplicate] function, private to
         [Jkind], which uses this map structure to deduplicate the with-bounds,
         but only during construction and after normalization. Internal ticket
         5086.*)
      type t = type_expr

      let compare = best_effort_compare_type_expr
    end)
  include M

  type map = With_bounds_type_info.t M.t
  type t = with_bounds_types

  let of_map : map -> with_bounds_types = Obj.magic
  let to_map : with_bounds_types -> map = Obj.magic

  let empty = empty |> of_map
  let is_empty t = t |> to_map |> is_empty
  let to_seq t = t |> to_map |> to_seq
  let of_seq s = of_seq s |> of_map
  let of_list l = l |> List.to_seq |> of_seq
  let singleton ty i = add ty i (to_map empty) |> of_map
  let map f t = map f (to_map t) |> of_map
  let merge f t1 t2 = merge f (to_map t1) (to_map t2) |> of_map
  let update te f t = update te f (to_map t) |> of_map
  let find_opt te t = find_opt te (to_map t)
  let for_all f t = for_all f (to_map t)
  let map_with_key f t =
    fold (fun key value acc ->
      let key, value = f key value in
      M.add key value acc) (to_map t) M.empty |> of_map
end

(* Constructor and accessors for [row_desc] *)

let create_row ~fields ~more ~closed ~fixed ~name =
  { row_fields=fields; row_more=more;
    row_closed=closed; row_fixed=fixed; row_name=name }

(* [row_fields] subsumes the original [row_repr] *)
let rec row_fields row =
  match get_desc row.row_more with
  | Tvariant row' ->
    row.row_fields @ row_fields row'
  | _ ->
    row.row_fields

let rec row_repr_no_fields row =
  match get_desc row.row_more with
  | Tvariant row' -> row_repr_no_fields row'
  | _ -> row

let row_more row = (row_repr_no_fields row).row_more
let row_closed row = (row_repr_no_fields row).row_closed
let row_fixed row = (row_repr_no_fields row).row_fixed
let row_name row = (row_repr_no_fields row).row_name

let rec get_row_field tag row =
  let rec find = function
    | (tag',f) :: fields ->
        if tag = tag' then f else find fields
    | [] ->
        match get_desc row.row_more with
        | Tvariant row' -> get_row_field tag row'
        | _ -> RFabsent
  in find row.row_fields

let set_row_name row row_name =
  let row_fields = row_fields row in
  let row = row_repr_no_fields row in
  {row with row_fields; row_name}

type row_desc_repr =
    Row of { fields: (label * row_field) list;
             more:type_expr;
             closed:bool;
             fixed:fixed_explanation option;
             name:(Path.t * type_expr list) option }

let row_repr row =
  let fields = row_fields row in
  let row = row_repr_no_fields row in
  Row { fields;
        more = row.row_more;
        closed = row.row_closed;
        fixed = row.row_fixed;
        name = row.row_name }

type row_field_view =
    Rpresent of type_expr option
  | Reither of bool * type_expr list * bool
        (* 1st true denotes a constant constructor *)
        (* 2nd true denotes a tag in a pattern matching, and
           is erased later *)
  | Rabsent

let rec row_field_repr_aux tl : row_field -> row_field = function
  | RFeither ({ext = {contents = RFnone}} as r) ->
      RFeither {r with arg_type = tl@r.arg_type}
  | RFeither {arg_type;
              ext = {contents = RFeither _ | RFpresent _ | RFabsent as rf}} ->
      row_field_repr_aux (tl@arg_type) rf
  | RFpresent (Some _) when tl <> [] ->
      RFpresent (Some (List.hd tl))
  | RFpresent _ as rf -> rf
  | RFabsent -> RFabsent

let row_field_repr fi =
  match row_field_repr_aux [] fi with
  | RFeither {no_arg; arg_type; matched} -> Reither (no_arg, arg_type, matched)
  | RFpresent t -> Rpresent t
  | RFabsent -> Rabsent

let rec row_field_ext (fi : row_field) =
  match fi with
  | RFeither {ext = {contents = RFnone} as ext} -> ext
  | RFeither {ext = {contents = RFeither _ | RFpresent _ | RFabsent as rf}} ->
      row_field_ext rf
  | _ -> Misc.fatal_error "Types.row_field_ext "

let rf_present oty = RFpresent oty
let rf_absent = RFabsent
let rf_either ?use_ext_of ~no_arg arg_type ~matched =
  let ext =
    match use_ext_of with
      Some rf -> row_field_ext rf
    | None -> ref RFnone
  in
  RFeither {no_arg; arg_type; matched; ext}

let rf_either_of = function
  | None ->
      RFeither {no_arg=true; arg_type=[]; matched=false; ext=ref RFnone}
  | Some ty ->
      RFeither {no_arg=false; arg_type=[ty]; matched=false; ext=ref RFnone}

let eq_row_field_ext rf1 rf2 =
  row_field_ext rf1 == row_field_ext rf2

let changed_row_field_exts l f =
  let exts = List.map row_field_ext l in
  f ();
  List.exists (fun r -> !r <> RFnone) exts

let match_row_field ~present ~absent ~either (f : row_field) =
  match f with
  | RFabsent -> absent ()
  | RFpresent t -> present t
  | RFeither {no_arg; arg_type; matched; ext} ->
      let e : row_field option =
        match !ext with
        | RFnone -> None
        | RFeither _ | RFpresent _ | RFabsent as e -> Some e
      in
      either no_arg arg_type matched (ext,e)

(**** Some type creators ****)

let new_id = Local_store.s_ref (-1)

let create_expr = Transient_expr.create

let proto_newty3 ~level ~scope desc  =
  incr new_id;
  create_expr desc ~level ~scope ~id:!new_id

                  (**********************************)
                  (*  Utilities for backtracking    *)
                  (**********************************)

let undo_change = function
    Ctype  (ty, desc) -> Transient_expr.set_desc ty desc
  | Ccompress (ty, desc, _) -> Transient_expr.set_desc ty desc
  | Clevel (ty, level) -> Transient_expr.set_level ty level
  | Cscope (ty, scope) -> Transient_expr.set_scope ty scope
  | Cname  (r, v)    -> r := v
  | Crow   r         -> r := RFnone
  | Ckind  (FKvar r) -> r.field_kind <- FKprivate
  | Ccommu (Cvar r)  -> r.commu <- Cunknown
  | Cuniv  (r, v)    -> r := v
  | Cmodes c -> Mode.undo_changes c
  | Cfun f -> f ()
  | Csort change -> Jkind_types.Sort.Change.undo change
  | Czero_alloc c -> Zero_alloc.Change.undo c

type snapshot = changes ref * int
let last_snapshot = Local_store.s_ref 0
let linked_variables = s_ref 0

let log_type ty =
  if ty.id <= !last_snapshot then log_change (Ctype (ty, ty.desc))
let link_type ty ty' =
  let ty = repr ty in
  let ty' = repr ty' in
  if ty == ty' then () else begin
  log_type ty;
  let desc = ty.desc in
  (match desc with
   | Tvar _ -> incr linked_variables
   | _ -> ());
  Transient_expr.set_desc ty (Tlink ty');
  (* Name is a user-supplied name for this unification variable (obtained
   * through a type annotation for instance). *)
  match desc, ty'.desc with
    Tvar { name }, Tvar { name = name'; jkind = jkind' } ->
      begin match name, name' with
      | Some _, None ->
        log_type ty';
        Transient_expr.set_desc ty' (Tvar { name; jkind = jkind' })
      | None, Some _ -> ()
      | Some _, Some _ ->
        if ty.level < ty'.level then begin
          log_type ty';
          Transient_expr.set_desc ty' (Tvar { name; jkind = jkind' })
        end
      | None, None   -> ()
      end
  | _ -> ()
  end
  (* ; assert (check_memorized_abbrevs ()) *)
  (*  ; check_expans [] ty' *)
(* TODO: consider eliminating set_type_desc, replacing it with link types *)
let set_type_desc ty td =
  let ty = repr ty in
  if td != ty.desc then begin
    log_type ty;
    Transient_expr.set_desc ty td
  end
(* TODO: separate set_level into two specific functions: *)
(*  set_lower_level and set_generic_level *)
let set_level ty level =
  let ty = repr ty in
  if level <> ty.level then begin
    if ty.id <= !last_snapshot then log_change (Clevel (ty, ty.level));
    Transient_expr.set_level ty level
  end

(* TODO: introduce a guard and rename it to set_higher_scope? *)
let set_scope ty scope =
  let ty = repr ty in
  let prev_scope = ty.scope land scope_mask in
  if scope <> prev_scope then begin
    if ty.id <= !last_snapshot then log_change (Cscope (ty, prev_scope));
    Transient_expr.set_scope ty scope
  end
let set_var_jkind ty jkind =
  let ty = repr ty in
  log_type ty;
  Transient_expr.set_var_jkind ty jkind
let set_jkind ty jkind =
  let ty = repr ty in
  log_type ty;
  Transient_expr.set_jkind ty jkind
let set_univar rty ty =
  log_change (Cuniv (rty, !rty)); rty := Some ty
let set_name nm v =
  log_change (Cname (nm, !nm)); nm := v

let rec link_row_field_ext ~(inside : row_field) (v : row_field) =
  match inside with
  | RFeither {ext = {contents = RFnone} as e} ->
      let RFeither _ | RFpresent _ | RFabsent as v = v in
      log_change (Crow e); e := v
  | RFeither {ext = {contents = RFeither _ | RFpresent _ | RFabsent as rf}} ->
      link_row_field_ext ~inside:rf v
  | _ -> invalid_arg "Types.link_row_field_ext"

let rec link_kind ~(inside : field_kind) (k : field_kind) =
  match inside with
  | FKvar ({field_kind = FKprivate} as rk) as inside ->
      (* prevent a loop by normalizing k and comparing it with inside *)
      let FKvar _ | FKpublic | FKabsent as k = field_kind_internal_repr k in
      if k != inside then begin
        log_change (Ckind inside);
        rk.field_kind <- k
      end
  | FKvar {field_kind = FKvar _ | FKpublic | FKabsent as inside} ->
      link_kind ~inside k
  | _ -> invalid_arg "Types.link_kind"

let rec commu_repr : commutable -> commutable = function
  | Cvar {commu = Cvar _ | Cok as commu} -> commu_repr commu
  | c -> c

let rec link_commu ~(inside : commutable) (c : commutable) =
  match inside with
  | Cvar ({commu = Cunknown} as rc) as inside ->
      (* prevent a loop by normalizing c and comparing it with inside *)
      let Cvar _ | Cok as c = commu_repr c in
      if c != inside then begin
        log_change (Ccommu inside);
        rc.commu <- c
      end
  | Cvar {commu = Cvar _ | Cok as inside} ->
      link_commu ~inside c
  | _ -> invalid_arg "Types.link_commu"

let set_commu_ok c = link_commu ~inside:c Cok

let snapshot () =
  let old = !last_snapshot in
  last_snapshot := !new_id;
  (!trail, old)

let rec rev_log accu = function
    Unchanged -> accu
  | Invalid -> assert false
  | Change (ch, next) ->
      let d = !next in
      next := Invalid;
      rev_log (ch::accu) d

let backtrack ~cleanup_abbrev (changes, old) =
  match !changes with
    Unchanged -> last_snapshot := old
  | Invalid -> failwith "Types.backtrack"
  | Change _ as change ->
      cleanup_abbrev ();
      let backlog = rev_log [] change in
      List.iter undo_change backlog;
      changes := Unchanged;
      last_snapshot := old;
      trail := changes

let undo_first_change_after (changes, _) =
  match !changes with
  | Change (ch, _) ->
      undo_change ch
  | _ -> ()

let rec rev_compress_log log r =
  match !r with
    Unchanged | Invalid ->
      log
  | Change (Ccompress _, next) ->
      rev_compress_log (r::log) next
  | Change (_, next) ->
      rev_compress_log log next

let undo_compress (changes, _old) =
  match !changes with
    Unchanged
  | Invalid -> ()
  | Change _ ->
      let log = rev_compress_log [] changes in
      List.iter
        (fun r -> match !r with
          Change (Ccompress (ty, desc, d), next) when ty.desc == d ->
            Transient_expr.set_desc ty desc; r := !next
        | _ -> ())
        log

let class_mode =
  let hint : _ Mode.Hint.const = Legacy Class in
  Mode.With_regionality.(of_const
    ~hint_monadic:hint
    ~hint_comonadic:hint
    Const.legacy)

(* In modules, we take classes as implicitly under a [@@ dynamic] modality. *)
let class_modality =
  Mode.(Modality.(
    Const.set (Monadic Staticity)
      (Monadic.Atom.Join_const Staticity.Dynamic) Const.id))

let toplevel_mode =
  let hint : _ Mode.Hint.const = Legacy Toplevel in
  Mode.With_regionality.(of_const
    ~hint_monadic:hint
    ~hint_comonadic:hint
    Const.legacy)

(* Merlin specific *)
let linked_variables () = !linked_variables

let is_valid (changes, _old) =
  match !changes with
  | Invalid -> false
  | _ -> true

let on_backtrack f =
  log_change (Cfun f)

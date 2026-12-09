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

open Misc
open Asttypes

type constant = Typedtree.constant

type mutable_flag = Immutable | Immutable_unique | Mutable

type compile_time_constant =
  | Big_endian
  | Word_size
  | Int_size
  | Max_wosize
  | Ostype_unix
  | Ostype_win32
  | Ostype_cygwin
  | Backend_type
  | Standard_library_default
  | Arch_amd64
  | Arch_arm64

type immediate_or_pointer =
  | Immediate
  | Gc_ignorable
  | Pointer

type field_read_semantics =
  | Reads_agree
  | Reads_vary

type has_initializer =
  | With_initializer
  | Uninitialized

include (struct

  type locality_mode =
    | Alloc_heap
    | Alloc_local

  type return_mode =
    | Maybe_alloc_stack
    | Not_alloc_stack

  type modify_mode =
    | Modify_heap
    | Modify_maybe_stack

  let alloc_heap = Alloc_heap

  let alloc_local =
    if Config.stack_allocation then Alloc_local
    else Alloc_heap

  let not_alloc_stack = Not_alloc_stack

  let maybe_alloc_stack : return_mode =
    if Config.stack_allocation then Maybe_alloc_stack
    else Not_alloc_stack

  let modify_heap = Modify_heap

  let modify_maybe_stack : modify_mode =
    if Config.stack_allocation then Modify_maybe_stack
    else Modify_heap

  let join_locality_mode a b =
    match a, b with
    | Alloc_local, _ | _, Alloc_local -> Alloc_local
    | Alloc_heap, Alloc_heap -> Alloc_heap

  let return_mode_to_locality_mode a =
    match a with
    | Maybe_alloc_stack -> Alloc_local
    | Not_alloc_stack -> Alloc_heap
end : sig

  type locality_mode = private
    | Alloc_heap
    | Alloc_local

  type return_mode = private
    | Maybe_alloc_stack
    | Not_alloc_stack

  type modify_mode = private
    | Modify_heap
    | Modify_maybe_stack

  val alloc_heap : locality_mode
  val alloc_local : locality_mode

  val not_alloc_stack : return_mode
  val maybe_alloc_stack : return_mode

  val modify_heap : modify_mode

  val modify_maybe_stack : modify_mode

  val join_locality_mode : locality_mode -> locality_mode -> locality_mode

  val return_mode_to_locality_mode : return_mode -> locality_mode
end)

let is_local_mode = function
  | Alloc_heap -> false
  | Alloc_local -> true

let is_heap_mode = function
  | Alloc_heap -> true
  | Alloc_local -> false

let sub_locality_mode a b =
  match a, b with
  | Alloc_heap, _ -> true
  | _, Alloc_local -> true
  | Alloc_local, Alloc_heap -> false

let eq_locality_mode a b =
  match a, b with
  | Alloc_heap, Alloc_heap -> true
  | Alloc_local, Alloc_local -> true
  | (Alloc_heap | Alloc_local), _ -> false

let is_maybe_alloc_stack = function
  | Not_alloc_stack -> false
  | Maybe_alloc_stack -> true

let is_not_alloc_stack = function
  | Not_alloc_stack -> true
  | Maybe_alloc_stack -> false

let eq_return_mode a b =
  match a, b with
  | Not_alloc_stack, Not_alloc_stack -> true
  | Maybe_alloc_stack, Maybe_alloc_stack -> true
  | (Not_alloc_stack | Maybe_alloc_stack), _ -> false

let locality_return_compat a b =
  match a, b with
  | Alloc_heap, _ -> true
  | _, Maybe_alloc_stack -> true
  | Alloc_local, Not_alloc_stack -> false

type staticity =
  | Static
  | Dynamic

type initialization_or_assignment =
  | Assignment of modify_mode
  | Heap_initialization
  | Root_initialization

type region_close =
  | Rc_normal
  | Rc_nontail
  | Rc_close_at_apply

type yielding_kind =
  | May_yield
  | Unyielding

let join_yielding_kind a b =
  match a, b with
  | May_yield, _ | _, May_yield -> May_yield
  | Unyielding, Unyielding -> Unyielding

type any_locality_mode = Scalar.any_locality_mode = Any_locality_mode

module Scalar = Scalar

module Phys_equal = struct
  type t = Eq | Noteq
end

module Gc_ignorable_class = struct
  type t = Scannable.Class.t

  let create cls =
    if not (Scannable.Class.is_gc_ignorable cls)
    then
      Misc.fatal_errorf
        "Lambda.Gc_ignorable_class.create: the GC cannot ignore the class %a"
        Scannable.Class.print cls;
    cls
end

type lazy_block_tag =
  | Lazy_tag
  | Forward_tag

let tag_of_lazy_tag = function
  | Lazy_tag -> Config.lazy_tag
  | Forward_tag -> Obj.forward_tag

type primitive =
  | Pbytes_to_string
  | Pbytes_of_string
  | Pignore
    (* Globals *)
  | Pgetglobal of Compilation_unit.t * staticity
  | Pgetpredef of Ident.t
  (* Operations on heap blocks *)
  | Pmakeblock of int * mutable_flag * block_shape * locality_mode
  | Pmakefloatblock of mutable_flag * locality_mode
  | Pmakeufloatblock of mutable_flag * locality_mode
  | Pmakelazyblock of lazy_block_tag
  | Pfield of int * immediate_or_pointer * field_read_semantics
  | Pfield_computed of field_read_semantics
  | Psetfield of int * immediate_or_pointer * initialization_or_assignment
  | Psetfield_computed of immediate_or_pointer * initialization_or_assignment
  | Pfloatfield of int * field_read_semantics * locality_mode
  | Pufloatfield of int * field_read_semantics
  (* CR-someday xclerc: the first argument of `Pmixedfield` and
     `Psetmixedfield` (the path / list of indices) should probably be
     abstracted so that we do not check in multiple places that its length is
     correct. *)
  | Pmixedfield of int list * mixed_block_shape_with_locality_mode
      * field_read_semantics
  | Psetfloatfield of int * initialization_or_assignment
  | Psetufloatfield of int * initialization_or_assignment
  | Psetmixedfield of int list * mixed_block_shape
      * initialization_or_assignment
  | Pduprecord of record_representation * int
  (* Unboxed products *)
  | Pmake_unboxed_product of layout list
  | Punboxed_product_field of int * layout list
  | Parray_element_size_in_bytes of array_kind
  (* Block indices *)
  | Pmake_idx_field of int
  | Pmake_idx_mixed_field of mixed_block_shape * int * int list
  | Pmake_idx_array of
      array_kind * array_index_kind * unit mixed_block_element * int list
  | Pidx_deepen of unit mixed_block_element * int list
  (* Context switches *)
  | Pwith_stack
  | Pwith_stack_preemptible
  | Pperform
  | Pcontinue
  | Pdiscontinue
  | Pdiscontinue_with_backtrace
  | Preperform
  (* External call *)
  | Pccall of external_call_description
  (* Exceptions *)
  | Praise of raise_kind
  (* Boolean operations *)
  | Psequand | Psequor | Pnot
  | Pphys_equal of Phys_equal.t
  (* Scalar operations *)
  | Pscalar of locality_mode Scalar.Operation.t
  | Poffsetref of int
  (* String operations *)
  | Pstringlength | Pstringrefu  | Pstringrefs
  | Pbyteslength | Pbytesrefu | Pbytessetu | Pbytesrefs | Pbytessets
  (* Array operations *)
  | Pmakearray of array_kind * mutable_flag * locality_mode
  | Pmakearray_dynamic of array_kind * locality_mode * has_initializer
  | Pduparray of array_kind * mutable_flag
  | Parrayblit of {
      src_mutability : mutable_flag;
      dst_array_set_kind : array_set_kind;
    }
  | Parraylength of array_kind
  | Parrayrefu of array_ref_kind * array_index_kind * mutable_flag
  | Parraysetu of array_set_kind * array_index_kind
  | Parrayrefs of array_ref_kind * array_index_kind * mutable_flag
  | Parraysets of array_set_kind * array_index_kind
  (* Test if the argument is a block or an immediate integer *)
  | Pisint of { variant_only : bool }
  (* Test if the argument is a null pointer *)
  | Pisnull
  (* Test if the (integer) argument is outside an interval *)
  | Pisout
  (* Operations on Bigarrays: (unsafe, #dimensions, kind, layout) *)
  | Pbigarrayref of bool * int * bigarray_kind * bigarray_layout
  | Pbigarrayset of bool * int * bigarray_kind * bigarray_layout
  (* size of the nth dimension of a Bigarray *)
  | Pbigarraydim of int
  (* load/set 8,16,32,64 bits from a string: (unsafe)*)
  (* load_i8/i16 is sign-extended *)
  | Pstring_load_i8 of { unsafe : bool; index_kind : array_index_kind;
                         tagged : bool }
  | Pstring_load_i16 of { unsafe : bool; index_kind : array_index_kind;
                          tagged : bool }
  | Pstring_load_16 of { unsafe : bool; index_kind : array_index_kind }
  | Pstring_load_32 of { unsafe : bool; index_kind : array_index_kind;
      mode : locality_mode; boxed : bool }
  | Pstring_load_f32 of { unsafe : bool; index_kind : array_index_kind;
      mode : locality_mode; boxed : bool }
  | Pstring_load_64 of { unsafe : bool; index_kind : array_index_kind;
      mode : locality_mode; boxed : bool }
  | Pstring_load_vec of
      { size : boxed_vector; unsafe : bool; index_kind : array_index_kind;
        mode : locality_mode; boxed : bool }
  | Pstring_load_mask of { unsafe : bool; index_kind : array_index_kind;
                           mode : locality_mode; boxed : bool }
  | Pbytes_load_i8 of { unsafe : bool; index_kind : array_index_kind;
                        tagged : bool }
  | Pbytes_load_i16 of { unsafe : bool; index_kind : array_index_kind;
                         tagged : bool }
  | Pbytes_load_16 of { unsafe : bool; index_kind : array_index_kind }
  | Pbytes_load_32 of { unsafe : bool; index_kind : array_index_kind;
      mode : locality_mode; boxed : bool }
  | Pbytes_load_f32 of { unsafe : bool; index_kind : array_index_kind;
      mode : locality_mode; boxed : bool }
  | Pbytes_load_64 of { unsafe : bool; index_kind : array_index_kind;
      mode : locality_mode; boxed : bool }
  | Pbytes_load_vec of
      { size : boxed_vector; unsafe : bool; index_kind : array_index_kind;
        mode : locality_mode; boxed : bool }
  | Pbytes_load_mask of { unsafe : bool; index_kind : array_index_kind;
                          mode : locality_mode; boxed : bool }
  | Pbytes_set_8 of { unsafe : bool; index_kind : array_index_kind;
                      tagged : bool }
  | Pbytes_set_16 of { unsafe : bool; index_kind : array_index_kind;
                       tagged : bool }
  | Pbytes_set_32 of { unsafe : bool; index_kind : array_index_kind;
      boxed : bool }
  | Pbytes_set_f32 of { unsafe : bool; index_kind : array_index_kind;
      boxed : bool }
  | Pbytes_set_64 of { unsafe : bool; index_kind : array_index_kind;
      boxed : bool }
  | Pbytes_set_vec of { size : boxed_vector; unsafe : bool;
                        index_kind : array_index_kind; boxed : bool }
  | Pbytes_set_mask of { unsafe : bool; index_kind : array_index_kind;
                         boxed : bool }
  (* load/set 8,16,32,64 bits from a
     (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t : (unsafe) *)
  (* load_i8/i16 is sign-extended *)
  | Pbigstring_load_i8 of { unsafe : bool; index_kind : array_index_kind;
                            tagged : bool }
  | Pbigstring_load_i16 of { unsafe : bool; index_kind : array_index_kind;
                             tagged : bool }
  | Pbigstring_load_16 of { unsafe : bool; index_kind : array_index_kind }
  | Pbigstring_load_32 of { unsafe : bool; index_kind : array_index_kind;
      mode : locality_mode; boxed : bool }
  | Pbigstring_load_f32 of { unsafe : bool; index_kind : array_index_kind;
      mode : locality_mode; boxed : bool }
  | Pbigstring_load_64 of { unsafe : bool; index_kind : array_index_kind;
      mode : locality_mode; boxed : bool }
  | Pbigstring_load_vec of {
      size : boxed_vector;
      checks : (len:int * align:int) option;
      index_kind : array_index_kind;
      mode : locality_mode;
      aligned : bool;
      boxed : bool }
  | Pbigstring_load_mask of { unsafe : bool; index_kind : array_index_kind;
                              mode : locality_mode; boxed : bool }
  | Pbigstring_set_8 of { unsafe : bool; index_kind : array_index_kind;
                          tagged : bool }
  | Pbigstring_set_16 of { unsafe : bool; index_kind : array_index_kind;
                           tagged : bool }
  | Pbigstring_set_32 of { unsafe : bool; index_kind : array_index_kind;
      boxed : bool }
  | Pbigstring_set_f32 of { unsafe : bool; index_kind : array_index_kind;
      boxed : bool }
  | Pbigstring_set_64 of { unsafe : bool; index_kind : array_index_kind;
      boxed : bool }
  | Pbigstring_set_vec of {
      size : boxed_vector;
      checks : (len:int * align:int) option;
      index_kind : array_index_kind;
      aligned : bool;
      boxed : bool }
  | Pbigstring_set_mask of { unsafe : bool; index_kind : array_index_kind;
                             boxed : bool }
  (* load/set SIMD vectors in GC-managed arrays *)
  | Pfloatarray_load_vec of { size : boxed_vector; unsafe : bool;
                              index_kind : array_index_kind;
                              mode : locality_mode; boxed : bool }
  | Pint_array_load_vec of { size : boxed_vector; unsafe : bool;
                             index_kind : array_index_kind;
                             mode : locality_mode; boxed : bool }
  | Punboxed_float_array_load_vec of { size : boxed_vector; unsafe : bool;
                                       index_kind : array_index_kind;
                                       mode : locality_mode; boxed : bool }
  | Punboxed_float32_array_load_vec of { size : boxed_vector; unsafe : bool;
                                         index_kind : array_index_kind;
                                         mode : locality_mode; boxed : bool }
  | Puntagged_int8_array_load_vec of { size : boxed_vector; unsafe : bool;
                                       index_kind : array_index_kind;
                                       mode : locality_mode; boxed : bool }
  | Puntagged_int16_array_load_vec of { size : boxed_vector; unsafe : bool;
                                        index_kind : array_index_kind;
                                        mode : locality_mode; boxed : bool }
  | Punboxed_int32_array_load_vec of { size : boxed_vector; unsafe : bool;
                                       index_kind : array_index_kind;
                                       mode : locality_mode; boxed : bool }
  | Punboxed_int64_array_load_vec of { size : boxed_vector; unsafe : bool;
                                       index_kind : array_index_kind;
                                       mode : locality_mode; boxed : bool }
  | Punboxed_nativeint_array_load_vec of { size : boxed_vector; unsafe : bool;
                                           index_kind : array_index_kind;
                                           mode : locality_mode; boxed : bool }
  | Pfloatarray_set_vec of { size : boxed_vector; unsafe : bool;
                             index_kind : array_index_kind; boxed : bool }
  | Pint_array_set_vec of { size : boxed_vector; unsafe : bool;
                            index_kind : array_index_kind; boxed : bool }
  | Punboxed_float_array_set_vec of { size : boxed_vector; unsafe : bool;
                                      index_kind : array_index_kind;
                                      boxed : bool }
  | Punboxed_float32_array_set_vec of { size : boxed_vector; unsafe : bool;
                                        index_kind : array_index_kind;
                                        boxed : bool }
  | Puntagged_int8_array_set_vec of { size : boxed_vector; unsafe : bool;
                                      index_kind : array_index_kind;
                                      boxed : bool }
  | Puntagged_int16_array_set_vec of { size : boxed_vector; unsafe : bool;
                                       index_kind : array_index_kind;
                                       boxed : bool }
  | Punboxed_int32_array_set_vec of { size : boxed_vector; unsafe : bool;
                                      index_kind : array_index_kind;
                                      boxed : bool }
  | Punboxed_int64_array_set_vec of { size : boxed_vector; unsafe : bool;
                                      index_kind : array_index_kind;
                                      boxed : bool }
  | Punboxed_nativeint_array_set_vec of { size : boxed_vector; unsafe : bool;
                                          index_kind : array_index_kind;
                                          boxed : bool }
  (* Compile time constants *)
  | Pctconst of compile_time_constant
  (* Integer to external pointer *)
  | Pint_as_pointer of locality_mode
  (* Atomic operations *)
  | Patomic_load_field of {immediate_or_pointer : immediate_or_pointer}
  | Patomic_load_mixed_field of {
    index : int;
    shape : mixed_block_shape;
  }
  | Patomic_set_field of
    {immediate_or_pointer : immediate_or_pointer; mode : modify_mode}
  | Patomic_set_mixed_field of {
    index : int;
    shape : mixed_block_shape;
    mode : modify_mode;
  }
  | Patomic_exchange_field of
    {immediate_or_pointer : immediate_or_pointer; mode : modify_mode}
  | Patomic_compare_exchange_field of
    {immediate_or_pointer : immediate_or_pointer; mode : modify_mode}
  | Patomic_compare_set_field of
    {immediate_or_pointer : immediate_or_pointer; mode : modify_mode}
  | Patomic_fetch_add_field
  | Patomic_add_field
  | Patomic_sub_field
  | Patomic_land_field
  | Patomic_lor_field
  | Patomic_lxor_field
  | Patomic_load_idx of
    { layout : layout }
  | Patomic_set_idx of
    { layout : layout; mode : modify_mode }
  | Patomic_exchange_idx of
    { layout : layout; mode : modify_mode }
  | Patomic_compare_exchange_idx of
    { layout : layout; mode : modify_mode }
  | Patomic_compare_set_idx of
    { layout : layout; mode : modify_mode }
  | Patomic_fetch_add_idx
  | Patomic_add_idx
  | Patomic_sub_idx
  | Patomic_land_idx
  | Patomic_lor_idx
  | Patomic_lxor_idx
  (* Inhibition of optimisation *)
  | Popaque of layout
  (* Statically-defined probes *)
  | Pprobe_is_enabled of { name: string; enabled_at_init: bool option }
  (* Primitives for [Obj] *)
  | Pobj_dup
  | Pobj_magic of layout
  | Punbox_unit
  | Punbox_vector of boxed_vector
  | Pbox_vector of boxed_vector * locality_mode
  | Punbox_mask
  | Pbox_mask of locality_mode
  | Pjoin_vec256
  | Psplit_vec256
  | Preinterpret_boxed_vector_as_tuple of boxed_vector
  | Preinterpret_tuple_as_boxed_vector of boxed_vector
  | Preinterpret_boxed_mask_as_tuple
  | Preinterpret_tuple_as_boxed_mask
  | Preinterpret_unboxed_int64_as_tagged_int63
  | Preinterpret_tagged_int63_as_unboxed_int64
  (* Jane Street extensions *)
  | Parray_to_iarray
  | Parray_of_iarray
  | Pget_header of locality_mode
  | Ppeek of peek_or_poke
  | Ppoke of peek_or_poke
  (* Fetching domain-local state *)
  | Pdls_get
  | Ptls_get
  | Pdomain_index
  | Pthread_self_id
  (* Poll for runtime actions *)
  | Ppoll
  | Pcpu_relax
  | Pget_idx of layout * Asttypes.mutable_flag
  | Pset_idx of layout * modify_mode
  | Pget_ptr of layout * Asttypes.mutable_flag
  | Pset_ptr of layout * modify_mode
  | Pget_ext_ptr of layout * Asttypes.mutable_flag
  | Pset_ext_ptr of layout * modify_mode
  | Pbox of layout * locality_mode
  | Punbox of layout

and extern_repr =
  | Same_as_ocaml_repr of Jkind.Sort.Const.t
  | Unpacked_product of Jkind.Sort.Const.t
  | Unboxed_float of boxed_float
  | Unboxed_vector of boxed_vector
  | Unboxed_mask
  | Unboxed_or_untagged_integer of unboxed_or_untagged_integer
  | Raw_pointer

and external_call_description =
  (extern_repr, extern_repr) Primitive.description_gen

and value_kind = (int list, value_shape option) Scannable.t

and value_shape =
  | Pboxedfloatval of boxed_float
  | Pboxedintval of boxed_integer
  | Pconstructors of (int * constructor_shape) list
  | Parrayval of array_kind
  | Pboxedvectorval of boxed_vector
  | Pboxedmaskval

and layout =
  | Ptop
  | Pvalue of value_kind
  | Punboxed_float of unboxed_float
  | Punboxed_or_untagged_integer of unboxed_or_untagged_integer
  | Punboxed_vector of unboxed_vector
  | Punboxed_mask
  | Pvoid
  | Punboxed_product of layout list
  | Pbottom
  | Psplicevar of Layout_ident.t

and block_shape =
  | All_value
  | Shape of mixed_block_shape

and 'a mixed_block_element =
  | Value of value_kind
  | Float_boxed of 'a
  | Float64
  | Float32
  | Bits8
  | Bits16
  | Bits32
  | Bits64
  | Vec128
  | Vec256
  | Vec512
  | Mask
  | Word
  | Untagged_immediate
  | Void
  | Product of 'a mixed_block_element array
  | Splice_variable of Layout_ident.t

and mixed_block_shape = unit mixed_block_element array

and mixed_block_shape_with_locality_mode
  = locality_mode mixed_block_element array

and record_representation =
  | Record_unboxed
  | Record_inlined of
      Types.tag * constructor_representation * variant_representation
  | Record_boxed
  | Record_float
  | Record_ufloat
  | Record_mixed of mixed_block_shape

and constructor_representation =
  | Constructor_uniform_value
  | Constructor_mixed of mixed_block_shape
  | Constructor_immediate_all_void

and variant_representation =
  | Variant_unboxed
  | Variant_boxed
  | Variant_extensible
  | Variant_with_null

and constructor_shape =
  | Constructor_shape_uniform of value_kind list
  | Constructor_shape_mixed of mixed_block_shape
  | Constructor_shape_undetermined

and array_kind =
    Pgenarray
  | Pvaluearray of Scannable.Class.t
  | Pfloatarray
  | Punboxedfloatarray of unboxed_float
  | Punboxedoruntaggedintarray of unboxed_or_untagged_integer
  | Punboxedvectorarray of unboxed_vector
  | Punboxedmaskarray
  | Pgcscannableproductarray of scannable_product_element_kind list
  | Pgcignorableproductarray of ignorable_product_element_kind list
  | Punspecializedarray

and array_ref_kind =
  | Pgenarray_ref of locality_mode
  | Pvaluearray_ref of Scannable.Class.t
  | Pfloatarray_ref of locality_mode
  | Punboxedfloatarray_ref of unboxed_float
  | Punboxedoruntaggedintarray_ref of unboxed_or_untagged_integer
  | Punboxedvectorarray_ref of unboxed_vector
  | Punboxedmaskarray_ref
  | Pgcscannableproductarray_ref of scannable_product_element_kind list
  | Pgcignorableproductarray_ref of ignorable_product_element_kind list
  | Punspecializedarray_ref of locality_mode

and array_set_kind =
  | Pgenarray_set of modify_mode
  | Pvaluearray_set of Scannable.Class.t * modify_mode
  | Pfloatarray_set
  | Punboxedfloatarray_set of unboxed_float
  | Punboxedoruntaggedintarray_set of unboxed_or_untagged_integer
  | Punboxedvectorarray_set of unboxed_vector
  | Punboxedmaskarray_set
  | Pgcscannableproductarray_set of
      modify_mode * scannable_product_element_kind list
  | Pgcignorableproductarray_set of ignorable_product_element_kind list
  | Punspecializedarray_set of modify_mode

and ignorable_product_element_kind =
  | Pvalue_ignorable of Gc_ignorable_class.t
  | Punboxedfloat_ignorable of unboxed_float
  | Punboxedvector_ignorable of unboxed_vector
  | Punboxedoruntaggedint_ignorable of unboxed_or_untagged_integer
  | Pproduct_ignorable of ignorable_product_element_kind list

and scannable_product_element_kind =
  | Pvalue_scannable of Scannable.Class.t
  | Pproduct_scannable of scannable_product_element_kind list

and array_index_kind =
  | Ptagged_int_index
  | Punboxed_or_untagged_integer_index of unboxed_or_untagged_integer

and unboxed_float = Primitive.unboxed_float =
  | Unboxed_float64
  | Unboxed_float32

and unboxed_or_untagged_integer = Primitive.unboxed_or_untagged_integer =
  | Unboxed_int64
  | Unboxed_nativeint
  | Unboxed_int32
  | Untagged_int16
  | Untagged_int8
  | Untagged_int

and unboxed_vector = Primitive.unboxed_vector =
  | Unboxed_vec128
  | Unboxed_vec256
  | Unboxed_vec512

and boxed_float = Primitive.boxed_float =
  | Boxed_float64
  | Boxed_float32

and boxed_integer = Primitive.boxed_integer =
  | Boxed_int64
  | Boxed_nativeint
  | Boxed_int32

and boxed_vector = Primitive.boxed_vector =
  | Boxed_vec128
  | Boxed_vec256
  | Boxed_vec512

and peek_or_poke =
  | Ppp_tagged_immediate
  | Ppp_untagged_immediate
  | Ppp_unboxed_float32
  | Ppp_unboxed_float
  | Ppp_untagged_int8
  | Ppp_untagged_int16
  | Ppp_unboxed_int32
  | Ppp_unboxed_int64
  | Ppp_unboxed_nativeint

and bigarray_kind =
    Pbigarray_unknown
  | Pbigarray_float16
  | Pbigarray_float32 | Pbigarray_float32_t
  | Pbigarray_float64
  | Pbigarray_sint8 | Pbigarray_uint8
  | Pbigarray_sint16 | Pbigarray_uint16
  | Pbigarray_int32 | Pbigarray_int64
  | Pbigarray_caml_int | Pbigarray_native_int
  | Pbigarray_complex32 | Pbigarray_complex64

and bigarray_layout =
    Pbigarray_unknown_layout
  | Pbigarray_c_layout
  | Pbigarray_fortran_layout

and raise_kind =
  | Raise_regular
  | Raise_reraise
  | Raise_notrace

let equal_raise_kind left right =
  match left, right with
  | Raise_regular, Raise_regular
  | Raise_reraise, Raise_reraise
  | Raise_notrace, Raise_notrace -> true
  | (Raise_regular | Raise_reraise | Raise_notrace), _ -> false

let fatal_error_unevaluated_splice_var ident =
  Misc.fatal_errorf
    "Splice variable %a should have been evaluated"
    Layout_ident.print ident

let any_value_class =
  Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:true
    ~may_be_ooh_block:true ~may_be_heap_block:true

let any_non_null_value_class =
  Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:false
    ~may_be_ooh_block:true ~may_be_heap_block:true

let tagged_int_class =
  Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:false
    ~may_be_ooh_block:false ~may_be_heap_block:false

let tagged_int_or_null_class =
  Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:true
    ~may_be_ooh_block:false ~may_be_heap_block:false

let gc_ignorable_or_null_class =
  Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:true
    ~may_be_ooh_block:true ~may_be_heap_block:false

let scannable_class_of_immediate_or_pointer = function
  | Immediate -> tagged_int_or_null_class
  | Gc_ignorable -> gc_ignorable_or_null_class
  | Pointer -> any_value_class

let value_kind_of_scannable_class : Scannable.Class.t -> value_kind =
  Scannable.of_class ~any_block:None

let scannable_class_of_value_kind : value_kind -> Scannable.Class.t =
  Scannable.to_class

let generic_value = value_kind_of_scannable_class any_value_class

let block_value_kind shape : value_kind =
  { null = false;
    tagged_ints = No_tagged_ints;
    blocks = Blocks { location = Ooh_or_heap; shape = Some shape }
  }

let variant_value_kind ~consts ~non_consts : value_kind =
  { null = false;
    tagged_ints =
      (match consts with [] -> No_tagged_ints | _ :: _ -> Tagged_ints consts);
    blocks =
      (match non_consts with
       | [] -> No_blocks
       | _ :: _ ->
         Blocks
           { location = Ooh_or_heap; shape = Some (Pconstructors non_consts) })
  }

let print_boxed_vector ppf t =
  match t with
  | Boxed_vec128 -> Format.pp_print_string ppf "Vec128"
  | Boxed_vec256 -> Format.pp_print_string ppf "Vec256"
  | Boxed_vec512 -> Format.pp_print_string ppf "Vec512"

let rec equal_value_shape x y =
  match x, y with
  | Pboxedfloatval f1, Pboxedfloatval f2 -> Primitive.equal_boxed_float f1 f2
  | Pboxedintval bi1, Pboxedintval bi2 -> Primitive.equal_boxed_integer bi1 bi2
  | Pboxedvectorval v1, Pboxedvectorval v2 -> Primitive.equal_boxed_vector v1 v2
  | Pboxedmaskval, Pboxedmaskval -> true
  | Parrayval elt_kind1, Parrayval elt_kind2 -> elt_kind1 = elt_kind2
  | Pconstructors non_consts1, Pconstructors non_consts2 ->
    let compare_by_tag (tag1, _) (tag2, _) = Int.compare tag1 tag2 in
    let non_consts1 = List.sort compare_by_tag non_consts1 in
    let non_consts2 = List.sort compare_by_tag non_consts2 in
    List.equal (fun (tag1, cstr1) (tag2, cstr2) ->
        Int.equal tag1 tag2
        && equal_constructor_shape cstr1 cstr2)
      non_consts1 non_consts2
  | (Pboxedfloatval _ | Pboxedintval _ | Pconstructors _ | Parrayval _
      | Pboxedvectorval _ | Pboxedmaskval), _ ->
    false

and equal_value_kind x y =
  Scannable.equal x y
    ~equal_shape:(Option.equal equal_value_shape)
    ~equal_ints:(fun consts1 consts2 ->
      List.equal Int.equal
        (List.sort Int.compare consts1) (List.sort Int.compare consts2))

and equal_mixed_block_element :
  type p.
    (p -> p -> bool) -> equal_value_kind:(value_kind -> value_kind -> bool)
    -> p mixed_block_element -> p mixed_block_element -> bool =
  fun eq_param ~equal_value_kind m1 m2 ->
  match m1, m2 with
  | Value v1, Value v2 -> equal_value_kind v1 v2
  | Float_boxed param1, Float_boxed param2 -> eq_param param1 param2
  | Float64, Float64
  | Float32, Float32
  | Bits8, Bits8
  | Bits16, Bits16
  | Bits32, Bits32
  | Bits64, Bits64
  | Vec128, Vec128
  | Vec256, Vec256
  | Vec512, Vec512
  | Mask, Mask
  | Word, Word
  | Untagged_immediate, Untagged_immediate
  | Void, Void -> true
  | Product es1, Product es2 ->
    Misc.Stdlib.Array.equal
      (equal_mixed_block_element eq_param ~equal_value_kind) es1 es2
  | Splice_variable id1, Splice_variable id2 -> Layout_ident.equal id1 id2
  | (Value _ | Float_boxed _ | Float64 | Float32
     | Bits8 | Bits16 | Bits32 | Bits64 | Vec128 | Vec256 | Vec512
     | Mask | Word | Untagged_immediate | Void | Product _
     | Splice_variable _), _ -> false

and equal_mixed_block_shape shape1 shape2 =
  Misc.Stdlib.Array.equal
    (equal_mixed_block_element Unit.equal ~equal_value_kind) shape1 shape2

and equal_constructor_shape x y =
  match x, y with
  | Constructor_shape_uniform fields1, Constructor_shape_uniform fields2 ->
      List.length fields1 = List.length fields2
      && List.for_all2 equal_value_kind fields1 fields2
  | Constructor_shape_mixed shape1, Constructor_shape_mixed shape2 ->
      equal_mixed_block_shape shape1 shape2
  | Constructor_shape_undetermined, Constructor_shape_undetermined -> true
  | (Constructor_shape_uniform _ | Constructor_shape_mixed _
    | Constructor_shape_undetermined), _ -> false

let equal_mixed_block_shape_up_to_value_kinds shape1 shape2 =
  Misc.Stdlib.Array.equal
    (equal_mixed_block_element Unit.equal ~equal_value_kind:(fun _ _ -> true))
    shape1 shape2

let equal_constructor_representation_up_to_value_kinds r1 r2 =
  match r1, r2 with
  | Constructor_uniform_value, Constructor_uniform_value -> true
  | Constructor_mixed shape1, Constructor_mixed shape2 ->
      equal_mixed_block_shape_up_to_value_kinds shape1 shape2
  | Constructor_immediate_all_void, Constructor_immediate_all_void -> true
  | (Constructor_uniform_value | Constructor_mixed _
    | Constructor_immediate_all_void), _ -> false

let equal_variant_representation r1 r2 =
  match r1, r2 with
  | Variant_unboxed, Variant_unboxed
  | Variant_boxed, Variant_boxed
  | Variant_extensible, Variant_extensible
  | Variant_with_null, Variant_with_null -> true
  | (Variant_unboxed | Variant_boxed | Variant_extensible | Variant_with_null),
    _ -> false

let equal_record_representation_up_to_value_kinds r1 r2 =
  match r1, r2 with
  | Record_unboxed, Record_unboxed
  | Record_boxed, Record_boxed
  | Record_float, Record_float
  | Record_ufloat, Record_ufloat -> true
  | Record_inlined (tag1, cr1, vr1), Record_inlined (tag2, cr2, vr2) ->
      Types.equal_tag tag1 tag2
      && equal_constructor_representation_up_to_value_kinds cr1 cr2
      && equal_variant_representation vr1 vr2
  | Record_mixed shape1, Record_mixed shape2 ->
      equal_mixed_block_shape_up_to_value_kinds shape1 shape2
  | (Record_unboxed | Record_inlined _ | Record_boxed | Record_float
    | Record_ufloat | Record_mixed _), _ -> false

let rec join_constructor_shape shape1 shape2 =
  match shape1, shape2 with
  | Constructor_shape_undetermined, _ | _, Constructor_shape_undetermined ->
      Constructor_shape_undetermined
  | Constructor_shape_uniform fields1, Constructor_shape_uniform fields2
    when List.length fields1 = List.length fields2 ->
      Constructor_shape_uniform (List.map2 join_value_kind fields1 fields2)
  | Constructor_shape_mixed shape1, Constructor_shape_mixed shape2 -> begin
      match join_mixed_block_shape shape1 shape2 with
      | Some shape -> Constructor_shape_mixed shape
      | None -> Constructor_shape_undetermined
    end
  | (Constructor_shape_uniform _ | Constructor_shape_mixed _), _ ->
      Constructor_shape_undetermined

and join_mixed_block_shape shape1 shape2 =
  if Array.length shape1 <> Array.length shape2 then None
  else
    Misc.Stdlib.Array.all_somes
      (Array.map2 join_mixed_block_element shape1 shape2)

and join_mixed_block_element (m1 : unit mixed_block_element)
    (m2 : unit mixed_block_element) : unit mixed_block_element option =
  match m1, m2 with
  | Value v1, Value v2 -> Some (Value (join_value_kind v1 v2))
  | Product es1, Product es2 when Array.length es1 = Array.length es2 ->
      Option.map (fun es -> Product es) (join_mixed_block_shape es1 es2)
  | Float_boxed (), Float_boxed () -> Some m1
  | Float64, Float64
  | Float32, Float32
  | Bits8, Bits8
  | Bits16, Bits16
  | Bits32, Bits32
  | Bits64, Bits64
  | Vec128, Vec128
  | Vec256, Vec256
  | Vec512, Vec512
  | Mask, Mask
  | Word, Word
  | Untagged_immediate, Untagged_immediate -> Some m1
  | Void, Void -> Some m1
  | Splice_variable id1, Splice_variable id2 when Layout_ident.equal id1 id2 ->
      Some m1
  | ( ( Value _ | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16
      | Bits32 | Bits64 | Vec128 | Vec256 | Vec512 | Mask | Word
      | Untagged_immediate | Void | Product _ | Splice_variable _ ),
      _ ) ->
      None

and join_non_consts non_consts1 non_consts2 =
  let sorted = List.sort (fun (tag1, _) (tag2, _) -> Int.compare tag1 tag2) in
  let rec merge l1 l2 =
    match l1, l2 with
    | [], l | l, [] -> l
    | (tag1, shape1) :: rest1, (tag2, shape2) :: rest2 ->
        if tag1 < tag2 then
          (tag1, shape1) :: merge rest1 l2
        else if tag2 < tag1 then
          (tag2, shape2) :: merge l1 rest2
        else
          let shape = join_constructor_shape shape1 shape2 in
          (tag1, shape) :: merge rest1 rest2
  in
  merge (sorted non_consts1) (sorted non_consts2)

(* A join keeps less than a least upper bound would: for example, the least
   upper bound of an integer and a block of known shape keeps the shape. Such a
   kind changes what the middle end unboxes. So a join gives up everything but
   null, unless the kinds differ only in outer nullability and outer block
   location, are both variants whose join puts no float record next to another
   constructor, both have every tagged integer and no known block shape, or are
   both arrays of values. Kinds whose fields differ in nullability or block
   location are different kinds here. *)
and join_value_kind (x : value_kind) (y : value_kind) : value_kind =
  let null = x.null || y.null in
  let anywhere (kind : value_kind) : value_kind =
    match kind.blocks with
    | No_blocks -> kind
    | Blocks { shape; location = _ } ->
      { kind with blocks = Blocks { shape; location = Ooh_or_heap } }
  in
  (* A kind with [No_tagged_ints] and [No_blocks] is the variant with no
     constructors. *)
  let constructors (kind : value_kind) =
    let consts =
      match kind.tagged_ints with
      | No_tagged_ints -> Some []
      | Tagged_ints consts -> Some consts
      | Any_tagged_int -> None
    in
    let non_consts =
      match kind.blocks with
      | No_blocks -> Some []
      | Blocks { shape = Some (Pconstructors non_consts); location = _ } ->
        Some non_consts
      | Blocks
          { shape =
              ( None
              | Some
                  ( Pboxedfloatval _ | Pboxedintval _ | Parrayval _
                  | Pboxedvectorval _ | Pboxedmaskval ) );
            location = _
          } ->
        None
    in
    match consts, non_consts with
    | Some consts, Some non_consts -> Some (consts, non_consts)
    | None, (None | Some _) | Some _, None -> None
  in
  (* A kind that holds every tagged integer, with no block shape. *)
  let is_class_with_any_tagged_int (kind : value_kind) =
    match kind with
    | { tagged_ints = Any_tagged_int;
        blocks = No_blocks | Blocks { shape = None; location = _ };
        null = _ } ->
      true
    | { tagged_ints = No_tagged_ints | Tagged_ints _ | Any_tagged_int;
        blocks = No_blocks | Blocks _;
        null = _ } ->
      false
  in
  (* The class of the elements of an array of values. *)
  let value_array_element_class (kind : value_kind) =
    match kind with
    | { tagged_ints = No_tagged_ints;
        blocks =
          Blocks { shape = Some (Parrayval (Pvaluearray cls)); location = _ };
        null = _ } ->
      Some cls
    | { tagged_ints = No_tagged_ints | Tagged_ints _ | Any_tagged_int;
        blocks = No_blocks | Blocks _;
        null = _ } ->
      None
  in
  if equal_value_kind { (anywhere x) with null } { (anywhere y) with null }
  then
    (* The kinds differ only in outer nullability and outer block location.
       The result is the first kind, or null if either may be null, with the
       block locations of both. Its constructors stay in the order of the
       first kind. *)
    Scannable.lub x y
      ~lub_ints:(fun ints _ -> ints)
      ~lub_shape:(fun shape _ -> shape)
  else
    match constructors x, constructors y with
    | Some (consts1, non_consts1), Some (consts2, non_consts2) ->
      let non_consts = join_non_consts non_consts1 non_consts2 in
      let consts = List.sort_uniq Int.compare (consts1 @ consts2) in
      (* A float record is a variant with no constant constructor whose only
         constructor has tag [Obj.double_array_tag]. Its fields are flat
         floats, although its shape gives them the kinds of boxed floats, so
         this tag must not appear next to another constructor. *)
      let has_float_record =
        List.mem_assoc Obj.double_array_tag non_consts
      in
      let has_one_constructor =
        match consts, non_consts with
        | [], [_] -> true
        | _, _ -> false
      in
      if has_float_record && not has_one_constructor
      then { generic_value with null }
      else
        (* [variant_value_kind] does not say whether the GC manages the
           blocks. That is an upper bound of both locations. The join does not
           compute a narrower one. *)
        { (variant_value_kind ~consts ~non_consts) with null }
    | None, (None | Some _) | Some _, None ->
      if is_class_with_any_tagged_int x && is_class_with_any_tagged_int y
      then
        value_kind_of_scannable_class
          (Scannable.Class.lub
             (scannable_class_of_value_kind x)
             (scannable_class_of_value_kind y))
      else
        match value_array_element_class x, value_array_element_class y with
        | Some cls1, Some cls2 ->
          (* An array whose elements are of either class. *)
          let shape =
            Some (Parrayval (Pvaluearray (Scannable.Class.lub cls1 cls2)))
          in
          Scannable.lub x y
            ~lub_ints:(fun ints _ -> ints)
            ~lub_shape:(fun _ _ -> shape)
        | None, (None | Some _) | Some _, None -> { generic_value with null }

let block_shape_of_value_kinds (vks : value_kind list option) : block_shape =
  match vks with
  | None -> All_value
  | Some vks -> Shape (Array.of_list (List.map (fun vk -> Value vk) vks))

(* CR rtjoa: This function is redundant with [Mixed_product_bytes], but it's
   duplicated for now. We should fix the module dependency structure *)
let rec is_value_or_void_element : _ mixed_block_element -> bool = function
  | Value _ -> true
  | Void -> true
  | Product elts -> Array.for_all is_value_or_void_element elts
  | Splice_variable var -> fatal_error_unevaluated_splice_var var
  | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
  | Vec128 | Vec256 | Vec512 | Mask | Word | Untagged_immediate ->
    false
(* CR layout poly: This function probably shouldn't exist at all and we should
   merge mixed_block_shape and block_shape. *)
let mixed_block_of_block_shape (shape : block_shape) : mixed_block_shape option
    =
  match shape with
  | All_value -> None
  | Shape shape ->
    if Array.for_all is_value_or_void_element shape
    then None
    else Some shape

let is_uniform_block_shape (shape : block_shape) : bool =
  Option.is_none (mixed_block_of_block_shape shape)

let singleton_product_shape_for_bytecode
    (shape : 'a mixed_block_element array) =
  match shape with
  | [| Product elements |] -> Some elements
  | _ -> None

let equal_layout x y =
  match x, y with
  | Pvalue x, Pvalue y -> equal_value_kind x y
  | Ptop, Ptop -> true
  | Pbottom, Pbottom -> true
  | _, _ -> false

let rec join_layout x y =
  match x, y with
  | Pbottom, l | l, Pbottom -> l
  | Ptop, _ | _, Ptop -> Ptop
  | Pvalue kind1, Pvalue kind2 -> Pvalue (join_value_kind kind1 kind2)
  | Pvoid, Pvoid -> Pvoid
  | Punboxed_product layouts1, Punboxed_product layouts2
    when List.length layouts1 = List.length layouts2 ->
      Punboxed_product (List.map2 join_layout layouts1 layouts2)
  | Punboxed_float f1, Punboxed_float f2
    when Primitive.equal_unboxed_float f1 f2 ->
      x
  | Punboxed_or_untagged_integer i1, Punboxed_or_untagged_integer i2
    when Primitive.equal_unboxed_or_untagged_integer i1 i2 ->
      x
  | Punboxed_vector v1, Punboxed_vector v2
    when Primitive.equal_unboxed_vector v1 v2 ->
      x
  | Punboxed_mask, Punboxed_mask -> x
  | Psplicevar id1, Psplicevar id2 when Layout_ident.equal id1 id2 -> x
  | ( ( Pvalue _ | Punboxed_float _ | Punboxed_or_untagged_integer _ | Pvoid
      | Punboxed_vector _ | Punboxed_mask | Punboxed_product _ | Psplicevar _ ),
      _ ) ->
      Misc.fatal_error "Lambda.join_layout: layouts of different sorts"

let rec equal_ignorable_product_element_kind k1 k2 =
  match k1, k2 with
  | Pvalue_ignorable cls1, Pvalue_ignorable cls2 ->
    Scannable.Class.equal
      (cls1 :> Scannable.Class.t) (cls2 :> Scannable.Class.t)
  | Punboxedfloat_ignorable f1, Punboxedfloat_ignorable f2 ->
    Primitive.equal_unboxed_float f1 f2
  | Punboxedvector_ignorable v1, Punboxedvector_ignorable v2 ->
    Primitive.equal_unboxed_vector v1 v2
  | Punboxedoruntaggedint_ignorable i1, Punboxedoruntaggedint_ignorable i2 ->
    Primitive.equal_unboxed_or_untagged_integer i1 i2
  | Pproduct_ignorable p1, Pproduct_ignorable p2 ->
    List.equal equal_ignorable_product_element_kind p1 p2
  | ( Pvalue_ignorable _ | Punboxedfloat_ignorable _
    | Punboxedoruntaggedint_ignorable _ | Pproduct_ignorable _
    | Punboxedvector_ignorable _), _ -> false

let must_be_value layout =
  match layout with
  | Pvalue v -> v
  | Pbottom ->
      (* Here, we want to get the [value_kind] corresponding to
         a [Pbottom] layout. Anything will do, we return [generic_value]
         as a default. *)
      generic_value
  | _ -> Misc.fatal_error "Layout is not a value"

type structured_constant =
    Const_base of constant
  | Const_block of int * structured_constant list
  | Const_mixed_block of int * mixed_block_shape * structured_constant list
  | Const_float_array of string list
  | Const_immstring of string
  | Const_float_block of string list
  | Const_null

type tailcall_attribute =
  | Tailcall_expectation of bool
    (* [@tailcall] and [@tailcall true] have [true],
       [@tailcall false] has [false] *)
  | Default_tailcall (* no [@tailcall] attribute *)

type inline_attribute =
  | Always_inline (* [@inline] or [@inline always] *)
  | Never_inline (* [@inline never] *)
  | Available_inline (* [@inline available] *)
  | Unroll of int (* [@unroll x] *)
  | Default_inline (* no [@inline] attribute *)

type inlined_attribute =
  | Always_inlined (* [@inlined] or [@inlined always] *)
  | Never_inlined (* [@inlined never] *)
  | Hint_inlined (* [@inlined hint] *)
  | Forward_inlined (* [@inlined forward] *)
  | Unroll of int (* [@unroll x] *)
  | Default_inlined (* no [@inlined] attribute *)

let equal_inline_attribute (x : inline_attribute) (y : inline_attribute) =
  match x, y with
  | Always_inline, Always_inline
  | Never_inline, Never_inline
  | Available_inline, Available_inline
  | Default_inline, Default_inline
    ->
    true
  | Unroll u, Unroll v ->
    u = v
  | (Always_inline | Never_inline
    | Available_inline | Unroll _ | Default_inline), _ ->
    false

let equal_inlined_attribute (x : inlined_attribute) (y : inlined_attribute) =
  match x, y with
  | Always_inlined, Always_inlined
  | Never_inlined, Never_inlined
  | Hint_inlined, Hint_inlined
  | Forward_inlined, Forward_inlined
  | Default_inlined, Default_inlined
    ->
    true
  | Unroll u, Unroll v ->
    u = v
  | (Always_inlined | Never_inlined
    | Hint_inlined | Forward_inlined | Unroll _ | Default_inlined), _ ->
    false

let forward_inlined_attribute () =
  if Clflags.target_is_native () && !Clflags.stubs_forward_inlining
  then Forward_inlined
  else Default_inlined

type probe_desc = { name: string; enabled_at_init: bool; }
type probe = probe_desc option

type specialise_attribute =
  | Always_specialise (* [@specialise] or [@specialise always] *)
  | Never_specialise (* [@specialise never] *)
  | Default_specialise (* no [@specialise] attribute *)

let equal_specialise_attribute x y =
  match x, y with
  | Always_specialise, Always_specialise
  | Never_specialise, Never_specialise
  | Default_specialise, Default_specialise ->
    true
  | (Always_specialise | Never_specialise | Default_specialise), _ ->
    false

type local_attribute =
  | Always_local (* [@local] or [@local always] *)
  | Never_local (* [@local never] *)
  | Default_local (* [@local maybe] or no [@local] attribute *)

type poll_attribute =
  | Error_poll (* [@poll error] *)
  | Default_poll (* no [@poll] attribute *)

type zero_alloc_attribute =
  | Default_zero_alloc
  | Check of { strict: bool;
               loc: Location.t;
               custom_error_msg: string option;
               partial: bool;
             }
  | Assume of { strict: bool;
                never_returns_normally: bool;
                never_raises: bool;
                loc: Location.t;
              }

type loop_attribute =
  | Always_loop (* [@loop] or [@loop always] *)
  | Never_loop (* [@loop never] *)
  | Default_loop (* no [@loop] attribute *)

type regalloc_attribute =
  | Default_regalloc
  | Regalloc of Clflags.Register_allocator.t

type regalloc_param_attribute =
  | Default_regalloc_params
  | Regalloc_params of string list
(* [@regalloc_param] attributes - can have multiple with string payloads *)

type curried_function_kind = { nlocal : int } [@@unboxed]

type function_kind = Curried of curried_function_kind | Tupled

type let_kind = Strict | Alias | StrictOpt

type unique_barrier =
  | May_be_pushed_down
  | Must_stay_here

let add_barrier_to_read ubr sem =
  match ubr with
  | May_be_pushed_down -> sem
  (* CR uniqueness: We lose some performance here since flambda2 does not
     perform certain optimizations on mutable reads. We should consider adding
     a third option between Reads_agree and Reads_vary that selectively enables
     those optimizations that are sound for reads from unique allocations. *)
  | Must_stay_here -> Reads_vary

let add_barrier_to_let_kind ubr str =
  match ubr, str with
  | May_be_pushed_down, str -> str
  | Must_stay_here, Strict -> Strict
  (* CR uniqueness: We lose some performance here since the new
     pattern-matching code in 5.3 looks at the binding_kind to determine whether
     an allocation is mutable or not. See [Matching.mut_of_binding_kind].
     This can cause the analysis to re-match on unique data. However, we ensure
     in the uniqueness analysis that guards can not change unique data during
     pattern-matching. This means that the rematches in 5.3 are unnecessary for
     unique data and it would be nice to avoid them. *)
  | Must_stay_here, (Alias|StrictOpt) -> StrictOpt

type meth_kind = Self | Public | Cached

let equal_meth_kind x y =
  match x, y with
  | Self, Self -> true
  | Public, Public -> true
  | Cached, Cached -> true
  | (Self | Public | Cached), _ -> false

type shared_code = (int * int) list

type static_label = Static_label.t

type unbox_return_attribute = locality_mode option

type function_attribute = {
  inline : inline_attribute;
  specialise : specialise_attribute;
  local: local_attribute;
  zero_alloc : zero_alloc_attribute;
  poll: poll_attribute;
  loop: loop_attribute;
  regalloc: regalloc_attribute;
  regalloc_param: regalloc_param_attribute;
  cold: bool;
  is_a_functor: bool;
  is_opaque: bool;
  stub: bool;
  tmc_candidate: bool;
  may_fuse_arity: bool;
  unbox_return: unbox_return_attribute;
}

type scoped_location = Debuginfo.Scoped_location.t

type parameter_attribute = {
  unbox_param: bool;
}

type debug_uid = Shape.Uid.t
let debug_uid_none = Shape.Uid.internal_not_actually_unique

type lparam = {
  name : Ident.t;
  debug_uid : debug_uid;
  layout : layout;
  attributes : parameter_attribute;
  mode : locality_mode
}

type pop_region =
  | Popped_region
  | Same_region

type lambda =
    Lvar of Ident.t
  | Lmutvar of Ident.t
  | Lconst of structured_constant
  | Lapply of lambda_apply
  | Lfunction of lfunction
  | Llet of let_kind * layout * Ident.t * debug_uid * lambda * lambda
  | Lmutlet of layout * Ident.t * debug_uid * lambda * lambda
  | Lletrec of rec_binding list * lambda
  | Lprim of primitive * lambda list * scoped_location
  | Lswitch of lambda * lambda_switch * scoped_location * layout
  | Lstringswitch of
      lambda * (string * lambda) list * lambda option * scoped_location * layout
  | Lstaticraise of static_label * lambda list
  | Lstaticcatch of
      lambda * (static_label * (Ident.t * debug_uid * layout) list) * lambda
      * pop_region * layout
  | Ltrywith of lambda * Ident.t * debug_uid * lambda * layout
  | Lifthenelse of lambda * lambda * lambda * layout
  | Lsequence of lambda * lambda
  | Lwhile of lambda_while
  | Lfor of lambda_for
  | Lassign of Ident.t * lambda
  | Lsend of
      meth_kind * lambda * lambda * lambda list
      * region_close * return_mode * scoped_location * layout
      * yielding_kind
  | Levent of lambda * lambda_event
  | Lifused of Ident.t * lambda
  | Lregion of lambda * layout
  | Lexclave of lambda
  | Lkindtemplate of lkindtemplate
  | Lkindinstantiate of lkindinstantiate
  | Ltemplate of lfunction
  | Linstantiate of lambda_apply

and rec_binding = {
  id : Ident.t;
  debug_uid : debug_uid;
  def : lfunction;
}

and lfunction =
  { kind: function_kind;
    params: lparam list;
    return: layout;
    body: lambda;
    attr: function_attribute; (* specified with [@inline] attribute *)
    loc: scoped_location;
    mode: locality_mode;
    ret_mode: return_mode;
    yielding: yielding_kind;
    (* [Unyielding] if fully applying the closure can never perform a free
       effect (it neither closes over nor is passed any yielding value).
       Only set precisely by [Translcore]; other construction sites
       conservatively default to [May_yield]. *)
  }

and lkindtemplate =
  { ktmpl_params: Layout_ident.t list;
    ktmpl_body: lfunction;
  }

and lkindinstantiate =
  { kinst_func: lambda;
    kinst_args: layout list;
    kinst_result_layout: layout;
    kinst_mode: return_mode;
    kinst_loc: scoped_location;
  }

and lambda_while =
  { wh_cond : lambda;
    wh_body : lambda;
  }

and lambda_for =
  { for_id : Ident.t;
    for_debug_uid : debug_uid;
    for_loc : scoped_location;
    for_from : lambda;
    for_to : lambda;
    for_dir : direction_flag;
    for_body : lambda;
  }

and lambda_apply =
  { ap_func : lambda;
    ap_args : lambda list;
    ap_result_layout : layout;
    ap_region_close : region_close;
    ap_mode : return_mode;
    ap_yielding : yielding_kind;
    ap_loc : scoped_location;
    ap_tailcall : tailcall_attribute;
    ap_inlined : inlined_attribute;
    ap_specialised : specialise_attribute;
    ap_probe : probe;
  }

and lambda_switch =
  { sw_numconsts: int;
    sw_consts: (int * lambda) list;
    sw_numblocks: int;
    sw_blocks: (int * lambda) list;
    sw_failaction : lambda option}

and lambda_event =
  { lev_loc: scoped_location;
    lev_kind: lambda_event_kind;
    lev_repr: int ref option;
    lev_env: Env.t }

and lambda_event_kind =
    Lev_before
  | Lev_after of Types.type_expr
  | Lev_function
  | Lev_pseudo

let rec try_to_find_location lam =
  (* This is very much best-effort and may overshoot, but will still likely be
     better than nothing. *)
  match lam with
  | Lprim (_, _, loc)
  | Lfunction { loc; _ }
  | Lkindtemplate { ktmpl_body = { loc; _ }; _ }
  | Ltemplate { loc; _ }
  | Lletrec ({ def = { loc; _ }; _ } :: _, _)
  | Lapply { ap_loc = loc; _ }
  | Lkindinstantiate { kinst_loc = loc; _ }
  | Linstantiate { ap_loc = loc; _ }
  | Lfor { for_loc = loc; _ }
  | Lswitch (_, _, loc, _)
  | Lstringswitch (_, _, _, loc, _)
  | Lsend (_, _, _, _, _, _, loc, _, _)
  | Levent (_, { lev_loc = loc; _ }) ->
    loc
  | Llet (_, _, _, _, lam, _)
  | Lmutlet (_, _, _, lam, _)
  | Lifthenelse (lam, _, _, _)
  | Lstaticcatch (lam, _, _, _, _)
  | Lstaticraise (_, lam :: _)
  | Lwhile { wh_cond = lam; _ }
  | Lsequence (lam, _)
  | Lassign (_, lam)
  | Lifused (_, lam)
  | Lregion (lam, _)
  | Lexclave lam
  | Ltrywith (lam, _, _, _, _) ->
    try_to_find_location lam
  | Lvar _ | Lmutvar _ | Lconst _ | Lletrec _ | Lstaticraise (_, []) ->
    Debuginfo.Scoped_location.Loc_unknown

let try_to_find_debuginfo lam =
  Debuginfo.from_location (try_to_find_location lam)

let fatal_error_invalid_constructor lambda =
  let loc =
    Debuginfo.Scoped_location.to_location (try_to_find_location lambda)
  in
  let name = match lambda with
    | Lvar _ -> "Lvar"
    | Lmutvar _ -> "Lmutvar"
    | Lconst _ -> "Lconst"
    | Lapply _ -> "Lapply"
    | Lfunction _ -> "Lfunction"
    | Llet _ -> "Llet"
    | Lmutlet _ -> "Lmutlet"
    | Lletrec _ -> "Lletrec"
    | Lprim _ -> "Lprim"
    | Lswitch _ -> "Lswitch"
    | Lstringswitch _ -> "Lstringswitch"
    | Lstaticraise _ -> "Lstaticraise"
    | Lstaticcatch _ -> "Lstaticcatch"
    | Ltrywith _ -> "Ltrywith"
    | Lifthenelse _ -> "Lifthenelse"
    | Lsequence _ -> "Lsequence"
    | Lwhile _ -> "Lwhile"
    | Lfor _ -> "Lfor"
    | Lassign _ -> "Lassign"
    | Lsend _ -> "Lsend"
    | Levent _ -> "Levent"
    | Lifused _ -> "Lifused"
    | Lregion _ -> "Lregion"
    | Lexclave _ -> "Lexclave"
    | Lkindtemplate _ -> "Lkindtemplate"
    | Lkindinstantiate _ -> "Lkindinstantiate"
    | Ltemplate _ -> "Ltemplate"
    | Linstantiate _ -> "Linstantiate"
  in
  Misc.fatal_errorf "Lambda constructor %s is not valid at this stage: %a"
    name Location.print_loc loc


type runtime_param =
  | Rp_argument_block of Global_module.t
  | Rp_main_module_block of Global_module.t
  | Rp_unit

type module_representation =
  | Module_value_only of { field_count : int }
  | Module_mixed of mixed_block_shape * mixed_block_shape_with_locality_mode

let module_representation_field_count = function
  | Module_value_only { field_count } -> field_count
  | Module_mixed (shape, _) -> Array.length shape

type main_module_block_format =
  | Mb_struct of { mb_repr : module_representation }
  | Mb_instantiating_functor of
      { mb_runtime_params : runtime_param list;
        mb_returned_repr : module_representation;
      }

let main_module_representation = function
  | Mb_struct { mb_repr } -> mb_repr
  | Mb_instantiating_functor _ -> Module_value_only { field_count = 1 }

type program =
  { compilation_unit : Compilation_unit.t;
    main_module_block_format : main_module_block_format;
    required_globals : Compilation_unit.Set.t;
    code : lambda }

let const_int n = Const_base (Const_int n)

let const_int8 n = Const_base (Const_int8 n)

let const_int16 n = Const_base (Const_int16 n)

let const_int32 n = Const_base (Const_int32 n)

let const_int64 n = Const_base (Const_int64 n)

let const_nativeint n = Const_base (Const_nativeint n)

let const_untagged_int n = Const_base (Const_untagged_int n)

let const_untagged_int8 n = Const_base (Const_untagged_int8 n)

let const_untagged_int16 n = Const_base (Const_untagged_int16 n)

let const_unboxed_int32 n = Const_base (Const_unboxed_int32 n)

let const_unboxed_int64 n = Const_base (Const_unboxed_int64 n)

let const_unboxed_nativeint n = Const_base (Const_unboxed_nativeint n)

let tagged_immediate n = Lconst (const_int n)

let int = Scalar.Maybe_naked.Value (Scalar.Integral.Width.Taggable Int)

let untagged_int = Scalar.Maybe_naked.Naked (Scalar.Integral.Width.Taggable Int)

let untagged_int8 =
  Scalar.Maybe_naked.Naked (Scalar.Integral.Width.Taggable Int8)

let untagged_int16 =
  Scalar.Maybe_naked.Naked (Scalar.Integral.Width.Taggable Int16)

let unboxed_int32 =
  Scalar.Maybe_naked.Naked
    (Scalar.Integral.Width.Boxable (Int32 Any_locality_mode))

let unboxed_int64 =
  Scalar.Maybe_naked.Naked
    (Scalar.Integral.Width.Boxable (Int64 Any_locality_mode))

let unboxed_nativeint =
  Scalar.Maybe_naked.Naked
    (Scalar.Integral.Width.Boxable (Nativeint Any_locality_mode))

let const_unit = const_int 0

let dummy_constant = tagged_immediate (0xBBBB / 2)

let array_index_to_layout = function
  | Ptagged_int_index -> Pvalue (value_kind_of_scannable_class tagged_int_class)
  | Punboxed_or_untagged_integer_index Untagged_int ->
    Punboxed_or_untagged_integer Untagged_int
  | Punboxed_or_untagged_integer_index Untagged_int8 ->
    Punboxed_or_untagged_integer Untagged_int8
  | Punboxed_or_untagged_integer_index Untagged_int16 ->
    Punboxed_or_untagged_integer Untagged_int16
  | Punboxed_or_untagged_integer_index Unboxed_int32 ->
    Punboxed_or_untagged_integer Unboxed_int32
  | Punboxed_or_untagged_integer_index Unboxed_int64 ->
    Punboxed_or_untagged_integer Unboxed_int64
  | Punboxed_or_untagged_integer_index Unboxed_nativeint ->
    Punboxed_or_untagged_integer Unboxed_nativeint

let array_index_to_scalar = function
  | Ptagged_int_index -> int
  | Punboxed_or_untagged_integer_index Untagged_int -> untagged_int
  | Punboxed_or_untagged_integer_index Untagged_int8 -> untagged_int8
  | Punboxed_or_untagged_integer_index Untagged_int16 -> untagged_int16
  | Punboxed_or_untagged_integer_index Unboxed_int32 -> unboxed_int32
  | Punboxed_or_untagged_integer_index Unboxed_int64 -> unboxed_int64
  | Punboxed_or_untagged_integer_index Unboxed_nativeint -> unboxed_nativeint

let const_scalar (kind : locality_mode Scalar.Integral.t) n =
  Lconst
    (match kind with
    | Value (Taggable Int) -> const_int n
    | Value (Taggable Int8) -> const_int8 (Numbers.Int8.of_int_exn n)
    | Value (Taggable Int16) -> const_int16 (Numbers.Int16.of_int_exn n)
    | Value (Boxable (Int32 _)) -> const_int32 (Int32.of_int n)
    | Value (Boxable (Int64 _)) -> const_int64 (Int64.of_int n)
    | Value (Boxable (Nativeint _)) -> const_nativeint (Targetint.of_int n)
    | Naked (Taggable Int) -> const_untagged_int n
    | Naked (Taggable Int8) -> const_untagged_int8 (Numbers.Int8.of_int_exn n)
    | Naked (Taggable Int16) ->
      const_untagged_int16 (Numbers.Int16.of_int_exn n)
    | Naked (Boxable (Int32 _)) -> const_unboxed_int32 (Int32.of_int n)
    | Naked (Boxable (Int64 _)) -> const_unboxed_int64 (Int64.of_int n)
    | Naked (Boxable (Nativeint _)) ->
      const_unboxed_nativeint (Targetint.of_int n))

let max_arity () =
  if Clflags.target_is_native () then 126 else max_int
  (* 126 = 127 (the maximal number of parameters supported in C--)
           - 1 (the hidden parameter containing the environment) *)

let lfunction' ~kind ~params ~return ~body ~attr ~loc ~mode ~ret_mode =
  assert (List.length params > 0);
  assert (List.length params <= max_arity ());
  (* A curried function type with n parameters has n arrows. Of these,
     the first [n-nlocal] have return mode Heap, while the remainder
     have return mode Local, except possibly the final one.

     That is, after supplying the first [n-nlocal] arguments, further
     partial applications must be locally allocated.

     A curried function with no local parameters or returns has kind
     [Curried {nlocal=0}]. *)
  begin match mode, kind with
  | Alloc_heap, Tupled -> ()
  | Alloc_local, Tupled ->
     (* Tupled optimisation does not apply to local functions *)
     assert false
  | mode, Curried {nlocal} ->
     let nparams = List.length params in
     assert (0 <= nlocal);
     assert (nlocal <= nparams);
     if is_maybe_alloc_stack ret_mode then assert (nlocal >= 1);
     if is_local_mode mode then assert (nlocal = nparams)
  end;
  { kind; params; return; body; attr; loc; mode; ret_mode;
    yielding = May_yield }

let lfunction ~kind ~params ~return ~body ~attr ~loc ~mode ~ret_mode =
  Lfunction (lfunction' ~kind ~params ~return ~body ~attr ~loc ~mode ~ret_mode)

let lfunction_with_yielding yielding (lf : lfunction) = { lf with yielding }

let lambda_unit = Lconst const_unit

let of_bool = function
  | true -> tagged_immediate 1
  | false -> tagged_immediate 0

(* CR vlaviron: review the following cases *)
let non_null_value shape = Pvalue (block_value_kind shape)
let layout_of_scannable_class cls = Pvalue (value_kind_of_scannable_class cls)
let layout_any_non_null_value =
  layout_of_scannable_class any_non_null_value_class

let split_vectors =
  match Target_system.architecture () with
  | X86_64 -> false
  | AArch64 -> true
  | IA32 | ARM | POWER | Z | Riscv ->
    Misc.fatal_error "Only x86-64 and arm64 are supported"

let layout_unit = layout_of_scannable_class tagged_int_class
let layout_bool = Pvalue (variant_value_kind ~consts:[0; 1] ~non_consts:[])
let layout_unboxed_unit = Pvoid
let layout_void = Pvoid
let layout_int = layout_of_scannable_class tagged_int_class
let layout_int_or_null = layout_of_scannable_class tagged_int_or_null_class
let layout_array kind = non_null_value (Parrayval kind)
let layout_block = layout_any_non_null_value
let layout_list =
  Pvalue
    (variant_value_kind ~consts:[0]
       ~non_consts:
         [0,
          Constructor_shape_uniform
            [generic_value;
             value_kind_of_scannable_class any_non_null_value_class]])
let layout_value_field = Pvalue generic_value
let layout_variant_arg = Pvalue generic_value
let layout_extensible_variant_constructor = layout_any_non_null_value
let layout_exception = layout_extensible_variant_constructor
let layout_function = layout_any_non_null_value
let layout_object = layout_any_non_null_value
let layout_poly_variant = layout_any_non_null_value
let layout_class = layout_any_non_null_value
let layout_module = layout_any_non_null_value
let layout_functor = layout_any_non_null_value
let layout_template_env = layout_any_non_null_value
let layout_boxed_float f = non_null_value (Pboxedfloatval f)
let layout_unboxed_float f = Punboxed_float f
let layout_unboxed_nativeint = Punboxed_or_untagged_integer Unboxed_nativeint
let layout_unboxed_int64 = Punboxed_or_untagged_integer Unboxed_int64
let layout_unboxed_int32 = Punboxed_or_untagged_integer Unboxed_int32
let layout_unboxed_int16 = Punboxed_or_untagged_integer Untagged_int16
let layout_unboxed_int8 = Punboxed_or_untagged_integer Untagged_int8
let layout_string = layout_any_non_null_value
let layout_unboxed_int ubi = Punboxed_or_untagged_integer ubi
let layout_boxed_int bi = non_null_value (Pboxedintval bi)
let layout_unboxed_mask =
  if split_vectors then layout_unboxed_int64 else Punboxed_mask

let layout_unboxed_tupled_vector v =
  let fields =
    match v with
    | Unboxed_vec128 -> [Punboxed_vector Unboxed_vec128]
    | Unboxed_vec256 ->
      [Punboxed_vector Unboxed_vec128; Punboxed_vector Unboxed_vec128]
    | Unboxed_vec512 ->
      [ Punboxed_vector Unboxed_vec128;
        Punboxed_vector Unboxed_vec128;
        Punboxed_vector Unboxed_vec128;
        Punboxed_vector Unboxed_vec128 ]
  in
  Punboxed_product fields

let layout_unboxed_vector v =
  match v with
  | Unboxed_vec128 -> Punboxed_vector Unboxed_vec128
  | Unboxed_vec256 | Unboxed_vec512 ->
    if split_vectors
    then layout_unboxed_tupled_vector v
    else Punboxed_vector v

let layout_boxed_vector v =  non_null_value (Pboxedvectorval v)
let layout_boxed_mask = non_null_value Pboxedmaskval

let layout_tupled_vector v =
  let fields =
    match v with
    | Boxed_vec128 -> [| Vec128 |]
    | Boxed_vec256 -> [| Vec128; Vec128 |]
    | Boxed_vec512 -> [| Vec128; Vec128; Vec128; Vec128 |]
  in
  non_null_value (Pconstructors [0, Constructor_shape_mixed fields])

let layout_tupled_mask =
  non_null_value (Pconstructors [0, Constructor_shape_mixed [| Bits64 |]])

let layout_predef_value = Pvalue generic_value

let layout_lazy = Pvalue generic_value
let layout_lazy_contents = Pvalue generic_value
let layout_any_value = Pvalue generic_value
let layout_letrec = layout_any_value
let layout_instance_var = Pvalue generic_value
let layout_method = Pvalue generic_value
let layout_initializer = Pvalue generic_value
let layout_array_comprehension_element = Pvalue generic_value
let layout_list_comprehension_element = Pvalue generic_value
let layout_probe_arg = Pvalue generic_value
let layout_block_idx = layout_unboxed_int64

let layout_unboxed_product layouts = Punboxed_product layouts

let unboxed_vector_of_boxed_vector = function
  | Boxed_vec128 -> Unboxed_vec128
  | Boxed_vec256 -> Unboxed_vec256
  | Boxed_vec512 -> Unboxed_vec512

(* CR ncourant: use [Ptop] or remove this as soon as possible. *)
let layout_top = layout_any_value
let layout_bottom = Pbottom

let mixed_block_element_for_module = Value generic_value
let mixed_block_element_with_locality_mode_for_module = Value generic_value

let default_function_attribute = {
  inline = Default_inline;
  specialise = Default_specialise;
  local = Default_local;
  zero_alloc = Default_zero_alloc ;
  poll = Default_poll;
  loop = Default_loop;
  regalloc = Default_regalloc;
  regalloc_param = Default_regalloc_params;
  cold = false;
  is_a_functor = false;
  is_opaque = false;
  stub = false;
  tmc_candidate = false;
  (* Plain functions ([fun] and [function]) set [may_fuse_arity] to [false] so
     that runtime arity matches syntactic arity in more situations.

     Many things compile to functions without having a notion of syntactic arity
     that survives typechecking, e.g. functors. Multi-arg functors are compiled
     as nested unary functions, and rely on the arity fusion in simplif to make
     them multi-argument. So, we keep arity fusion turned on by default for now.
  *)
  may_fuse_arity = true;
  unbox_return = None;
}

let default_stub_attribute =
  { default_function_attribute with stub = true; zero_alloc = Default_zero_alloc }

let default_param_attribute = { unbox_param = false }

(* Build sharing keys *)
(*
   Those keys are later compared with Stdlib.compare.
   For that reason, they should not include cycles.
*)

let max_raw = 32

let make_key e =
  let exception Not_simple in
  let count = ref 0   (* Used for controlling size *)
  and make_key = Ident.make_key_generator () in
  (* make_key is used for normalizing let-bound variables *)
  let rec tr_rec env e =
    incr count ;
    if !count > max_raw then raise Not_simple ; (* Too big ! *)
    match e with
    | Lvar id
    | Lmutvar id ->
      begin
        try Ident.find_same id env
        with Not_found -> e
      end
    | Lconst  (Const_base (Const_string _)) ->
        (* Mutable constants are not shared *)
        raise Not_simple
    | Lconst _ -> e
    | Lapply ap ->
        Lapply {ap with ap_func = tr_rec env ap.ap_func;
                        ap_args = tr_recs env ap.ap_args;
                        ap_loc = Loc_unknown}
    | Lkindinstantiate inst ->
        Lkindinstantiate { inst with kinst_func = tr_rec env inst.kinst_func;
                                     kinst_loc = Loc_unknown}
    | Linstantiate inst ->
        Linstantiate { inst with ap_func = tr_rec env inst.ap_func;
                                 ap_args = tr_recs env inst.ap_args;
                                 ap_loc = Loc_unknown}
    | Llet (Alias,_k,x,_x_duid,ex,e) -> (* Ignore aliases -> substitute *)
        let ex = tr_rec env ex in
        tr_rec (Ident.add x ex env) e
    | Llet ((Strict | StrictOpt),_k,x,_x_duid,ex,Lvar v) when Ident.same v x ->
        tr_rec env ex
    | Llet (str,k,x,_x_duid,ex,e) ->
     (* Because of side effects, keep other lets with normalized names.
        Debug uids are erased, like locations, so that they do not get in
        the way of sharing. *)
        let ex = tr_rec env ex in
        let y = make_key x in
        Llet (str,k,y,debug_uid_none,ex,tr_rec (Ident.add x (Lvar y) env) e)
    | Lmutlet (k,x,_x_duid,ex,e) ->
        let ex = tr_rec env ex in
        let y = make_key x in
        Lmutlet (k,y,debug_uid_none,ex,tr_rec (Ident.add x (Lmutvar y) env) e)
    | Lprim (p,es,_) ->
        Lprim (p,tr_recs env es, Loc_unknown)
    | Lswitch (e,sw,loc,kind) ->
        Lswitch (tr_rec env e,tr_sw env sw,loc,kind)
    | Lstringswitch (e,sw,d,_,kind) ->
        Lstringswitch
          (tr_rec env e,
           List.map (fun (s,e) -> s,tr_rec env e) sw,
           tr_opt env d,
          Loc_unknown,kind)
    | Lstaticraise (i,es) ->
        Lstaticraise (i,tr_recs env es)
    | Lstaticcatch (e1,xs,e2, r, kind) ->
        Lstaticcatch (tr_rec env e1,xs,tr_rec env e2, r, kind)
    | Ltrywith (e1,x,x_duid,e2,kind) ->
        Ltrywith (tr_rec env e1,x,x_duid,tr_rec env e2,kind)
    | Lifthenelse (cond,ifso,ifnot,kind) ->
        Lifthenelse (tr_rec env cond,tr_rec env ifso,tr_rec env ifnot,kind)
    | Lsequence (e1,e2) ->
        Lsequence (tr_rec env e1,tr_rec env e2)
    | Lassign (x,e) ->
        Lassign (x,tr_rec env e)
    | Lsend (m,e1,e2,es,pos,mo,_loc,layout,yielding) ->
        Lsend (m,tr_rec env e1,tr_rec env e2,tr_recs env es,pos,mo,Loc_unknown,
               layout,yielding)
    | Lifused (id,e) -> Lifused (id,tr_rec env e)
    | Lregion (e,layout) -> Lregion (tr_rec env e,layout)
    | Lexclave e -> Lexclave (tr_rec env e)
    | Lletrec _|Lfunction _ | Lkindtemplate _ | Ltemplate _
    | Lfor _ | Lwhile _
(* Beware: (PR#6412) the event argument to Levent
   may include cyclic structure of type Type.typexpr *)
    | Levent _ ->
        raise Not_simple

  and tr_recs env es = List.map (tr_rec env) es

  and tr_sw env sw =
    { sw with
      sw_consts = List.map (fun (i,e) -> i,tr_rec env e) sw.sw_consts ;
      sw_blocks = List.map (fun (i,e) -> i,tr_rec env e) sw.sw_blocks ;
      sw_failaction = tr_opt env sw.sw_failaction ; }

  and tr_opt env = function
    | None -> None
    | Some e -> Some (tr_rec env e) in

  try
    Some (tr_rec Ident.empty e)
  with Not_simple -> None

(***************)

let name_lambda strict arg layout fn =
  match arg with
    Lvar id -> fn id
  | _ ->
      let id = Ident.create_local "let" in
      let id_debug_uid = debug_uid_none in
      Llet(strict, layout, id, id_debug_uid, arg, fn id)

let name_lambda_list args fn =
  let rec name_list names = function
    [] -> fn (List.rev names)
  | (Lvar _ as arg, _) :: rem ->
      name_list (arg :: names) rem
  | (arg, layout) :: rem ->
      let id = Ident.create_local "let" in
      let id_debug_uid = debug_uid_none in
      Llet(Strict, layout, id, id_debug_uid, arg,
           name_list (Lvar id :: names) rem)
  in
  name_list [] args


let iter_opt f = function
  | None -> ()
  | Some e -> f e

let shallow_iter ~tail ~non_tail:f = function
    Lvar _
  | Lmutvar _
  | Lconst _ -> ()
  | Lapply{ap_func = fn; ap_args = args} ->
      f fn; List.iter f args
  | Lfunction{body} ->
      f body
  | Llet(_, _k, _id, _duid, arg, body)
  | Lmutlet(_k, _id, _duid, arg, body) ->
      f arg; tail body
  | Lletrec(decl, body) ->
      tail body;
      List.iter (fun { def } -> f (Lfunction def)) decl
  | Lprim (Psequand, [l1; l2], _)
  | Lprim (Psequor, [l1; l2], _) ->
      f l1;
      tail l2
  | Lprim(_p, args, _loc) ->
      List.iter f args
  | Lswitch(arg, sw,_,_) ->
      f arg;
      List.iter (fun (_key, case) -> tail case) sw.sw_consts;
      List.iter (fun (_key, case) -> tail case) sw.sw_blocks;
      iter_opt tail sw.sw_failaction
  | Lstringswitch (arg,cases,default,_,_) ->
      f arg ;
      List.iter (fun (_,act) -> tail act) cases ;
      iter_opt tail default
  | Lstaticraise (_,args) ->
      List.iter f args
  | Lstaticcatch(e1, _, e2, _, _kind) ->
      tail e1; tail e2
  | Ltrywith(e1, _, _, e2,_) ->
      f e1; tail e2
  | Lifthenelse(e1, e2, e3,_) ->
      f e1; tail e2; tail e3
  | Lsequence(e1, e2) ->
      f e1; tail e2
  | Lwhile {wh_cond; wh_body} ->
      f wh_cond; f wh_body
  | Lfor {for_from; for_to; for_body} ->
      f for_from; f for_to; f for_body
  | Lassign(_, e) ->
      f e
  | Lsend (_k, met, obj, args, _, _, _, _, _) ->
      List.iter f (met::obj::args)
  | Levent (e, _evt) ->
      tail e
  | Lifused (_v, e) ->
      tail e
  | Lregion (e, _) ->
      f e
  | Lexclave e ->
      tail e
  | Lkindtemplate {ktmpl_body={body}} ->
      f body
  | Lkindinstantiate {kinst_func} ->
      f kinst_func
  | Ltemplate {body} ->
      f body
  | Linstantiate {ap_func = fn; ap_args = args} ->
      f fn; List.iter f args

let iter_head_constructor f l =
  shallow_iter ~tail:f ~non_tail:f l

let is_evaluated = function
  | Lconst _ | Lvar _ | Lfunction _ -> true
  | _ -> false

let rec free_variables = function
  | Lvar id
  | Lmutvar id -> Ident.Set.singleton id
  | Lconst _ -> Ident.Set.empty
  | Lapply{ap_func = fn; ap_args = args} ->
      free_variables_list (free_variables fn) args
  | Lfunction lfun ->
      free_variables_lfun lfun
  | Llet(_, _k, id, _duid, arg, body)
  | Lmutlet(_k, id, _duid, arg, body) ->
      Ident.Set.union
        (free_variables arg)
        (Ident.Set.remove id (free_variables body))
  | Lletrec(decl, body) ->
      let set =
        free_variables_list (free_variables body)
          (List.map (fun { def } -> Lfunction def) decl)
      in
      Ident.Set.diff set
        (Ident.Set.of_list (List.map (fun { id } -> id) decl))
  | Lprim(_p, args, _loc) ->
      free_variables_list Ident.Set.empty args
  | Lswitch(arg, sw,_,_) ->
      let set =
        free_variables_list
          (free_variables_list (free_variables arg)
             (List.map snd sw.sw_consts))
          (List.map snd sw.sw_blocks)
      in
      begin match sw.sw_failaction with
      | None -> set
      | Some failaction -> Ident.Set.union set (free_variables failaction)
      end
  | Lstringswitch (arg,cases,default,_,_) ->
      let set =
        free_variables_list (free_variables arg)
          (List.map snd cases)
      in
      begin match default with
      | None -> set
      | Some default -> Ident.Set.union set (free_variables default)
      end
  | Lstaticraise (_,args) ->
      free_variables_list Ident.Set.empty args
  | Lstaticcatch(body, (_, params), handler, _, _kind) ->
      Ident.Set.union
        (Ident.Set.diff
           (free_variables handler)
           (Ident.Set.of_list (List.map fst3 params)))
        (free_variables body)
  | Ltrywith(body, param, _duid, handler, _) ->
      Ident.Set.union
        (Ident.Set.remove
           param
           (free_variables handler))
        (free_variables body)
  | Lifthenelse(e1, e2, e3, _) ->
      Ident.Set.union
        (Ident.Set.union (free_variables e1) (free_variables e2))
        (free_variables e3)
  | Lsequence(e1, e2) ->
      Ident.Set.union (free_variables e1) (free_variables e2)
  | Lwhile {wh_cond; wh_body} ->
      Ident.Set.union (free_variables wh_cond) (free_variables wh_body)
  | Lfor {for_id; for_from; for_to; for_body} ->
      Ident.Set.union (free_variables for_from)
        (Ident.Set.union (free_variables for_to)
           (Ident.Set.remove for_id (free_variables for_body)))
  | Lassign(id, e) ->
      Ident.Set.add id (free_variables e)
  | Lsend (_k, met, obj, args, _, _, _, _, _) ->
      free_variables_list
        (Ident.Set.union (free_variables met) (free_variables obj))
        args
  | Levent (lam, _evt) ->
      free_variables lam
  | Lifused (_v, e) ->
      (* Shouldn't v be considered a free variable ? *)
      free_variables e
  | Lregion (e, _) ->
      free_variables e
  | Lexclave e ->
      free_variables e
  | Lkindtemplate {ktmpl_body} ->
      free_variables_lfun ktmpl_body
  | Lkindinstantiate {kinst_func = fn} ->
      free_variables fn
  | Ltemplate tmpl ->
      free_variables_lfun tmpl
  | Linstantiate {ap_func = fn; ap_args = args} ->
      free_variables_list (free_variables fn) args

and free_variables_list set exprs =
  List.fold_left (fun set expr -> Ident.Set.union (free_variables expr) set)
    set exprs

and free_variables_lfun {body; params} =
  Ident.Set.diff (free_variables body)
    (Ident.Set.of_list (List.map (fun p -> p.name) params))

(* The sort variables that [Slambda] looks up when evaluating a term. *)

let sort_vars_of_list f xs =
  List.fold_left (fun set x -> Layout_ident.Set.union set (f x))
    Layout_ident.Set.empty xs

let rec sort_vars_of_mixed_block_element
  : type a. a mixed_block_element -> Layout_ident.Set.t = function
  | Splice_variable var -> Layout_ident.Set.singleton var
  | Product elements -> sort_vars_of_mixed_block_shape elements
  | Value _ | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32
  | Bits64 | Vec128 | Vec256 | Vec512 | Mask | Word | Untagged_immediate | Void
    ->
      Layout_ident.Set.empty

and sort_vars_of_mixed_block_shape
  : type a. a mixed_block_element array -> Layout_ident.Set.t = fun shape ->
  Array.fold_left
    (fun set element ->
       Layout_ident.Set.union set (sort_vars_of_mixed_block_element element))
    Layout_ident.Set.empty shape

let rec sort_vars_of_layout = function
  | Psplicevar var -> Layout_ident.Set.singleton var
  | Punboxed_product layouts -> sort_vars_of_list sort_vars_of_layout layouts
  | Pvalue value_kind -> sort_vars_of_value_kind value_kind
  | Ptop | Punboxed_float _ | Punboxed_or_untagged_integer _
  | Punboxed_vector _ | Punboxed_mask | Pvoid | Pbottom ->
      Layout_ident.Set.empty

and sort_vars_of_value_kind (kind : value_kind) =
  match kind.blocks with
  | Blocks { shape = Some (Pconstructors non_consts); location = _ } ->
      sort_vars_of_list
        (fun (_, shape) -> sort_vars_of_constructor_shape shape)
        non_consts
  | No_blocks
  | Blocks
      { shape =
          ( None
          | Some
              ( Pboxedfloatval _ | Pboxedintval _ | Parrayval _
              | Pboxedvectorval _ | Pboxedmaskval ) );
        location = _ } ->
      Layout_ident.Set.empty

and sort_vars_of_constructor_shape = function
  | Constructor_shape_undetermined -> Layout_ident.Set.empty
  | Constructor_shape_uniform value_kinds ->
      sort_vars_of_list sort_vars_of_value_kind value_kinds
  | Constructor_shape_mixed shape -> sort_vars_of_mixed_block_shape shape

let rec sort_vars_of_structured_constant = function
  | Const_mixed_block (_, shape, consts) ->
      Layout_ident.Set.union
        (sort_vars_of_mixed_block_shape shape)
        (sort_vars_of_list sort_vars_of_structured_constant consts)
  | Const_block (_, consts) ->
      sort_vars_of_list sort_vars_of_structured_constant consts
  | Const_base _ | Const_float_array _ | Const_immstring _
  | Const_float_block _ | Const_null ->
      Layout_ident.Set.empty

let sort_vars_of_block_shape = function
  | All_value -> Layout_ident.Set.empty
  | Shape shape -> sort_vars_of_mixed_block_shape shape

let sort_vars_of_record_representation = function
  | Record_mixed shape | Record_inlined (_, Constructor_mixed shape, _) ->
      sort_vars_of_mixed_block_shape shape
  | Record_unboxed | Record_boxed | Record_float | Record_ufloat
  | Record_inlined
      (_, (Constructor_uniform_value | Constructor_immediate_all_void), _) ->
      Layout_ident.Set.empty

let sort_vars_of_primitive = function
  | Pmakeblock (_, _, shape, _) -> sort_vars_of_block_shape shape
  | Pduprecord (repr, _) -> sort_vars_of_record_representation repr
  | Pmixedfield (_, shape, _) -> sort_vars_of_mixed_block_shape shape
  | Psetmixedfield (_, shape, _)
  | Patomic_load_mixed_field { index = _; shape }
  | Patomic_set_mixed_field { index = _; shape; mode = _ }
  | Pmake_idx_mixed_field (shape, _, _) ->
      sort_vars_of_mixed_block_shape shape
  | Pmake_idx_array (_, _, element, _) | Pidx_deepen (element, _) ->
      sort_vars_of_mixed_block_element element
  | Pmake_unboxed_product layouts | Punboxed_product_field (_, layouts) ->
      sort_vars_of_list sort_vars_of_layout layouts
  | Popaque layout
  | Pobj_magic layout
  | Pget_idx (layout, _)
  | Pset_idx (layout, _)
  | Pget_ptr (layout, _)
  | Pset_ptr (layout, _)
  | Pget_ext_ptr (layout, _)
  | Pset_ext_ptr (layout, _)
  | Patomic_load_idx { layout }
  | Patomic_set_idx { layout; mode = _ }
  | Patomic_exchange_idx { layout; mode = _ }
  | Patomic_compare_exchange_idx { layout; mode = _ }
  | Patomic_compare_set_idx { layout; mode = _ }
  | Pbox (layout, _)
  | Punbox layout ->
      sort_vars_of_layout layout
  | Pbytes_to_string | Pbytes_of_string | Pignore
  | Pgetglobal _
  | Pgetpredef _ | Pmakefloatblock _ | Pmakeufloatblock _ | Pmakelazyblock _
  | Pfield _
  | Pfield_computed _ | Psetfield _ | Psetfield_computed _ | Pfloatfield _
  | Psetfloatfield _ | Psetufloatfield _ | Pufloatfield _
  | Parray_element_size_in_bytes _ | Pmake_idx_field _ | Pwith_stack
  | Pwith_stack_preemptible | Pperform | Pcontinue | Pdiscontinue
  | Pdiscontinue_with_backtrace | Preperform | Pccall _ | Praise _ | Psequand
  | Psequor | Pnot | Pphys_equal _ | Pscalar _ | Poffsetref _ | Pstringlength
  | Pstringrefu | Pstringrefs | Pbyteslength | Pbytesrefu | Pbytessetu
  | Pbytesrefs | Pbytessets | Pmakearray _ | Pmakearray_dynamic _ | Pduparray _
  | Parrayblit _ | Parraylength _ | Parrayrefu _ | Parraysetu _ | Parrayrefs _
  | Parraysets _ | Pisint _ | Pisnull | Pisout | Pbigarrayref _ | Pbigarrayset _
  | Pbigarraydim _ | Pstring_load_i8 _ | Pstring_load_i16 _ | Pstring_load_16 _
  | Pstring_load_32 _ | Pstring_load_f32 _ | Pstring_load_64 _
  | Pstring_load_vec _ | Pbytes_load_i8 _ | Pbytes_load_i16 _ | Pbytes_load_16 _
  | Pstring_load_mask _ | Pbytes_load_32 _ | Pbytes_load_f32 _
  | Pbytes_load_64 _ | Pbytes_load_vec _ | Pbytes_load_mask _ | Pbytes_set_8 _
  | Pbytes_set_16 _ | Pbytes_set_32 _ | Pbytes_set_f32 _ | Pbytes_set_64 _
  | Pbytes_set_vec _ | Pbigstring_load_i8 _ | Pbytes_set_mask _
  | Pbigstring_load_i16 _ | Pbigstring_load_16 _ | Pbigstring_load_32 _
  | Pbigstring_load_f32 _ | Pbigstring_load_64 _ | Pbigstring_load_vec _
  | Pbigstring_load_mask _ | Pbigstring_set_8 _ | Pbigstring_set_16 _
  | Pbigstring_set_32 _ | Pbigstring_set_f32 _ | Pbigstring_set_64 _
  | Pbigstring_set_vec _ | Pbigstring_set_mask _ | Pfloatarray_load_vec _
  | Pint_array_load_vec _ | Punboxed_float_array_load_vec _
  | Punboxed_float32_array_load_vec _ | Puntagged_int8_array_load_vec _
  | Puntagged_int16_array_load_vec _ | Punboxed_int32_array_load_vec _
  | Punboxed_int64_array_load_vec _ | Punboxed_nativeint_array_load_vec _
  | Pfloatarray_set_vec _ | Pint_array_set_vec _
  | Punboxed_float_array_set_vec _ | Punboxed_float32_array_set_vec _
  | Puntagged_int8_array_set_vec _ | Puntagged_int16_array_set_vec _
  | Punboxed_int32_array_set_vec _ | Punboxed_int64_array_set_vec _
  | Punboxed_nativeint_array_set_vec _ | Pctconst _ | Pint_as_pointer _
  | Patomic_load_field _ | Patomic_set_field _ | Patomic_exchange_field _
  | Patomic_compare_exchange_field _ | Patomic_compare_set_field _
  | Patomic_fetch_add_field | Patomic_add_field | Patomic_sub_field
  | Patomic_land_field | Patomic_lor_field | Patomic_lxor_field
  | Patomic_fetch_add_idx | Patomic_add_idx | Patomic_sub_idx | Patomic_land_idx
  | Patomic_lor_idx | Patomic_lxor_idx | Pprobe_is_enabled _ | Pobj_dup
  | Punbox_unit | Punbox_vector _ | Pbox_vector _ | Punbox_mask | Pbox_mask _
  | Pjoin_vec256 | Psplit_vec256 | Preinterpret_boxed_vector_as_tuple _
  | Preinterpret_tuple_as_boxed_vector _
  | Preinterpret_boxed_mask_as_tuple | Preinterpret_tuple_as_boxed_mask
  | Preinterpret_unboxed_int64_as_tagged_int63
  | Preinterpret_tagged_int63_as_unboxed_int64 | Parray_to_iarray
  | Parray_of_iarray | Pget_header _ | Ppeek _ | Ppoke _ | Pdls_get | Ptls_get
  | Pdomain_index | Pthread_self_id | Ppoll | Pcpu_relax ->
      Layout_ident.Set.empty

let rec free_sort_vars = function
  | Lvar _ | Lmutvar _ -> Layout_ident.Set.empty
  | Lconst const -> sort_vars_of_structured_constant const
  | Lapply{ap_func = fn; ap_args = args; ap_result_layout = layout}
  | Linstantiate{ap_func = fn; ap_args = args; ap_result_layout = layout} ->
      free_sort_vars_list (sort_vars_of_layout layout) (fn :: args)
  | Lfunction lfun | Ltemplate lfun ->
      free_sort_vars_lfun lfun
  | Llet(_, layout, _id, _duid, arg, body)
  | Lmutlet(layout, _id, _duid, arg, body) ->
      free_sort_vars_list (sort_vars_of_layout layout) [arg; body]
  | Lletrec(decl, body) ->
      free_sort_vars_list (free_sort_vars body)
        (List.map (fun { def } -> Lfunction def) decl)
  | Lprim(p, args, _loc) ->
      free_sort_vars_list (sort_vars_of_primitive p) args
  | Lswitch(arg, sw, _, layout) ->
      let set =
        free_sort_vars_list
          (free_sort_vars_list (sort_vars_of_layout layout)
             (arg :: List.map snd sw.sw_consts))
          (List.map snd sw.sw_blocks)
      in
      begin match sw.sw_failaction with
      | None -> set
      | Some failaction ->
          Layout_ident.Set.union set (free_sort_vars failaction)
      end
  | Lstringswitch (arg, cases, default, _, layout) ->
      let set =
        free_sort_vars_list (sort_vars_of_layout layout)
          (arg :: List.map snd cases)
      in
      begin match default with
      | None -> set
      | Some default -> Layout_ident.Set.union set (free_sort_vars default)
      end
  | Lstaticraise (_,args) ->
      free_sort_vars_list Layout_ident.Set.empty args
  | Lstaticcatch(body, (_, params), handler, _, layout) ->
      let param_sort_vars =
        sort_vars_of_list (fun (_, _, layout) -> sort_vars_of_layout layout)
          params
      in
      free_sort_vars_list
        (Layout_ident.Set.union param_sort_vars (sort_vars_of_layout layout))
        [body; handler]
  | Ltrywith(body, _param, _duid, handler, layout) ->
      free_sort_vars_list (sort_vars_of_layout layout) [body; handler]
  | Lifthenelse(e1, e2, e3, layout) ->
      free_sort_vars_list (sort_vars_of_layout layout) [e1; e2; e3]
  | Lsequence(e1, e2) ->
      Layout_ident.Set.union (free_sort_vars e1) (free_sort_vars e2)
  | Lwhile {wh_cond; wh_body} ->
      Layout_ident.Set.union (free_sort_vars wh_cond) (free_sort_vars wh_body)
  | Lfor {for_from; for_to; for_body} ->
      free_sort_vars_list Layout_ident.Set.empty [for_from; for_to; for_body]
  | Lassign(_id, e) ->
      free_sort_vars e
  | Lsend (_k, met, obj, args, _, _, _, layout, _) ->
      free_sort_vars_list (sort_vars_of_layout layout) (met :: obj :: args)
  | Levent (lam, _evt) ->
      free_sort_vars lam
  | Lifused (_v, e) ->
      free_sort_vars e
  | Lregion (e, layout) ->
      Layout_ident.Set.union (free_sort_vars e) (sort_vars_of_layout layout)
  | Lexclave e ->
      free_sort_vars e
  | Lkindtemplate {ktmpl_params; ktmpl_body} ->
      Layout_ident.Set.diff (free_sort_vars_lfun ktmpl_body)
        (Layout_ident.Set.of_list ktmpl_params)
  | Lkindinstantiate {kinst_func = fn; kinst_args; kinst_result_layout} ->
      Layout_ident.Set.union
        (sort_vars_of_list sort_vars_of_layout
           (kinst_result_layout :: kinst_args))
        (free_sort_vars fn)

and free_sort_vars_list set exprs =
  List.fold_left
    (fun set expr -> Layout_ident.Set.union (free_sort_vars expr) set)
    set exprs

and free_sort_vars_lfun {body; params; return} =
  Layout_ident.Set.union (free_sort_vars body)
    (sort_vars_of_list sort_vars_of_layout
       (return :: List.map (fun p -> p.layout) params))

(* Check if an action has a "when" guard *)
let static_label_sequence = Static_label.make_sequence ()

let next_raise_count () =
  Static_label.get_and_incr static_label_sequence

(* Anticipated staticraise, for guards *)
let staticfail = Lstaticraise (Static_label.fail,[])

let rec is_guarded = function
  | Lifthenelse(_cond, _body, Lstaticraise (lbl,[]),_) when Static_label.equal lbl Static_label.fail -> true
  | Llet(_str, _k, _id, _duid, _lam, body) -> is_guarded body
  | Levent(lam, _ev) -> is_guarded lam
  | _ -> false

let rec patch_guarded patch = function
  | Lifthenelse (cond, body, Lstaticraise (lbl,[]), kind) when Static_label.equal lbl Static_label.fail ->
      Lifthenelse (cond, body, patch, kind)
  | Llet(str, k, id, duid, lam, body) ->
      Llet (str, k, id, duid, lam, patch_guarded patch body)
  | Levent(lam, ev) ->
      Levent (patch_guarded patch lam, ev)
  | _ -> fatal_error "Lambda.patch_guarded"

let scannable_class_of_separability sep =
  if Jkind_axis.Separability.(le sep (upper_bound_if_is_always_immediate ()))
  then tagged_int_or_null_class else any_value_class

let rec transl_mixed_product_element (element : Types.mixed_block_element)
  : unit mixed_block_element
  = match element with
  | Scannable { separability; _ } ->
    Value
      (value_kind_of_scannable_class
         (scannable_class_of_separability separability))
  | Float_boxed -> Float_boxed ()
  | Float64 -> Float64
  | Float32 -> Float32
  | Bits8 -> Bits8
  | Bits16 -> Bits16
  | Bits32 -> Bits32
  | Bits64 -> Bits64
  | Vec128 -> Vec128
  | Vec256 when split_vectors -> Product [| Vec128; Vec128 |]
  | Vec256 -> Vec256
  | Vec512 when split_vectors ->
    Product [| Vec128; Vec128; Vec128; Vec128 |]
  | Vec512 -> Vec512
  | Mask when split_vectors -> Bits64
  | Mask -> Mask
  | Word -> Word
  | Untagged_immediate -> Untagged_immediate
  | Void -> Void
  | Product shape -> Product (transl_mixed_product_shape shape)
  | Addressable elt ->
    (* CR box: Addressability should be preserved here once it affects boxed
       representations *)
    transl_mixed_product_element elt

and transl_mixed_product_shape shape =
  Array.map transl_mixed_product_element shape

let mixed_block_shape_has_splices shape =
  let rec has_splices : 'a mixed_block_element -> bool = function
    | Splice_variable _ -> true
    | Product shape -> Array.exists has_splices shape
    | Value _ | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16
    | Bits32 | Bits64 | Vec128 | Vec256 | Vec512 | Mask | Word
    | Untagged_immediate | Void -> false
  in
  Array.exists has_splices shape

let rec mixed_block_element_for_read ~get_value_kind ~get_mode i
    (elt : unit mixed_block_element) =
  match elt with
  | Value kind ->
    let for_read : value_kind = get_value_kind i in
    Value { kind with null = for_read.null }
  | Float_boxed () -> Float_boxed (get_mode i)
  | Float64 -> Float64
  | Float32 -> Float32
  | Bits8 -> Bits8
  | Bits16 -> Bits16
  | Bits32 -> Bits32
  | Bits64 -> Bits64
  | Vec128 -> Vec128
  | Vec256 ->
    if split_vectors
    then Product [|Vec128; Vec128|]
    else Vec256
  | Vec512 ->
    if split_vectors
    then Product [|Vec128; Vec128; Vec128; Vec128|]
    else Vec512
  | Mask -> if split_vectors then Bits64 else Mask
  | Word -> Word
  | Untagged_immediate -> Untagged_immediate
  | Void -> Void
  | Product shapes ->
    let get_value_kind _ = generic_value in
    Product (mixed_product_shape_for_read ~get_value_kind ~get_mode shapes)
  | Splice_variable id -> Splice_variable id

and mixed_product_shape_for_read ~get_value_kind ~get_mode shape =
  Array.mapi (mixed_block_element_for_read ~get_value_kind ~get_mode) shape

let mod_field ?(read_semantics=Reads_agree) pos = function
  | Module_value_only _ ->
    Pfield(pos, Pointer, read_semantics)
  | Module_mixed (_, shape_for_read) ->
    Pmixedfield([pos], shape_for_read, read_semantics)

let rec transl_layout (layout : Jkind_types.Layout.Const.t)
    : unit mixed_block_element =
  match layout with
  | Genvar (var, _axes) -> Splice_variable (Layout_ident.of_sort_var var)
  | Product layouts ->
      Product (Array.of_list (List.map transl_layout layouts))
  | Addressable layout -> transl_layout layout
  | Base (base, axes) ->
      Types.mixed_block_element_of_base base axes
      |> transl_mixed_product_element
  | Box (_, axes) ->
      Types.mixed_block_element_of_base Scannable axes
      |> transl_mixed_product_element
  | Any _ | Univar _ ->
      fatal_error "Lambda.transl_layout: unrepresentable layout"

let transl_module_representation repr =
  let sorts = Array.map Jkind.Sort.default_for_transl_and_get repr in
  if Array.for_all Jkind.Sort.Const.is_scannable sorts
  then Module_value_only { field_count = Array.length sorts }
  else
    (* The shape here is potentially an underapproximation, since the scannable
       axes in [shape] will all be [max]. This should not matter, though, since
       it is not possible to reassign / directly mutate a [val] in a module. *)
    let shape =
      Array.map
        (fun sort ->
           transl_layout
             (Jkind.Layout.Const.of_sort_const sort
                Jkind_types.Scannable_axes.max))
        sorts
    in
    Module_mixed
      ( shape,
        mixed_product_shape_for_read
        ~get_value_kind:(fun _ -> generic_value)
        ~get_mode:(fun _ ->
           fatal_error "Lambda.transl_module_representation: \
                          unexpected [Float_boxed].") shape)

(* Translate an access path *)

let rec transl_address loc = function
  | Env.Aunit (cu, mode) ->
    let staticity = Mode.With_regionality.proj_monadic Staticity mode in
    let staticity =
      match Mode.Staticity.zap_to_floor_exn staticity with
      | Static -> Static
      | Dynamic -> Dynamic
    in
    Lprim(Pgetglobal (cu, staticity), [], loc)
  | Env.Alocal id ->
      if Ident.is_predef id
      then Lprim (Pgetpredef id, [], loc)
      else Lvar id
  | Env.Adot(addr, module_repr, pos) ->
      let module_repr = transl_module_representation module_repr in
      Lprim(mod_field pos module_repr, [transl_address loc addr], loc)

let transl_path find loc env path =
  match
    find ~loc:(Debuginfo.Scoped_location.to_location loc) path env
  with
  | exception Not_found ->
      fatal_error ("Cannot find address for: " ^ (Path.name path))
  | addr -> transl_address loc addr

(* Translation of identifiers *)

let transl_module_path loc env path =
  transl_path Env.find_module_address loc env path

let transl_value_path loc env path =
  transl_path Env.find_value_address loc env path

let transl_extension_path loc env path =
  transl_path Env.find_constructor_address loc env path

let transl_class_path loc env path =
  transl_path Env.find_class_address loc env path

let transl_prim modname field =
  let mod_ident = Ident.create_persistent modname in
  let env = Env.add_persistent_structure mod_ident (Lazy.force Env.initial) in
  match Env.open_pers_signature modname env with
  | exception Not_found ->
      fatal_errorf "Module %s unavailable." modname
    | _path, env -> (
      match Env.find_value_by_name_lazy (Longident.Lident field) env with
      | exception Not_found ->
          fatal_errorf "Primitive %s.%s not found." modname field
        (* Loc_unknown is appropriate here: this references a compiler-internal
            primitive with no corresponding user source location. *)
      | path, _ -> transl_value_path Loc_unknown env path
    )

(* Compile a sequence of expressions *)

let rec make_sequence fn = function
    [] -> lambda_unit
  | [x] -> fn x
  | x::rem ->
      let lam = fn x in Lsequence(lam, make_sequence fn rem)

(* Apply a substitution to a lambda-term.
   Assumes that the image of the substitution is out of reach
   of the bound variables of the lambda-term (no capture). *)

type substitution_functions = {
  subst_lambda : lambda -> lambda;
  subst_lfunction : lfunction -> lfunction;
}

let build_substs update_env ?(freshen_bound_variables = false) s =
  (* [s] contains a partial substitution for the free variables of the
     input term.

     During our traversal of the term we maintain a second environment
     [l] with all the bound variables of the input term in the current
     scope, mapped to either themselves or freshened versions of
     themselves when [freshen_bound_variables] is set. *)
  let bind id duid l =
    let id' = if not freshen_bound_variables then id else Ident.rename id in
    id', duid, Ident.Map.add id id' l
  in
  let bind_many ids l =
    List.fold_right (fun (id, duid, rhs) (ids', l) ->
        let id', duid', l = bind id duid l in
        ((id', duid', rhs) :: ids' , l)
      ) ids ([], l)
  in
  let bind_params params l =
    List.fold_right (fun (p: lparam) (params', l) ->
        let name', duid', l = bind p.name p.debug_uid l in
        ({ p with name = name'; debug_uid = duid' } :: params' , l)
      ) params ([], l)
  in
  let bind_rec ids l =
    List.fold_right (fun (rb: rec_binding) (ids', l) ->
        let id', duid', l = bind rb.id rb.debug_uid l in
        ({ rb with id = id'; debug_uid = duid' } :: ids' , l)
      ) ids ([], l)
  in
  let rec subst s l lam =
    match lam with
    | Lvar id as lam ->
        begin match Ident.Map.find id l with
          | id' -> Lvar id'
          | exception Not_found ->
             (* note: as this point we know [id] is not a bound
                variable of the input term, otherwise it would belong
                to [l]; it is a free variable of the input term. *)
             begin try Ident.Map.find id s with Not_found -> lam end
        end
    | Lmutvar id as lam ->
       begin match Ident.Map.find id l with
          | id' -> Lmutvar id'
          | exception Not_found ->
             (* Note: a mutable [id] should not appear in [s].
                Keeping the behavior of Lvar case for now. *)
             begin try Ident.Map.find id s with Not_found -> lam end
        end
    | Lconst _ as l -> l
    | Lapply ap ->
        Lapply{ap with ap_func = subst s l ap.ap_func;
                      ap_args = subst_list s l ap.ap_args}
    | Lkindinstantiate inst ->
        Lkindinstantiate { inst with kinst_func = subst s l inst.kinst_func }
    | Linstantiate inst ->
        Linstantiate { inst with ap_func = subst s l inst.ap_func;
                                ap_args = subst_list s l inst.ap_args }
    | Lfunction lf ->
        Lfunction (subst_lfun s l lf)
    | Lkindtemplate {ktmpl_params; ktmpl_body} ->
        Lkindtemplate
          { ktmpl_params;
            ktmpl_body = subst_lfun s l ktmpl_body;
          }
    | Ltemplate lf ->
        Ltemplate (subst_lfun s l lf)
    | Llet(str, k, id, duid, arg, body) ->
        let id, duid, l' = bind id duid l in
        Llet(str, k, id, duid, subst s l arg, subst s l' body)
    | Lmutlet(k, id, duid, arg, body) ->
        let id, duid, l' = bind id duid l in
        Lmutlet(k, id, duid, subst s l arg, subst s l' body)
    | Lletrec(decl, body) ->
        let decl, l' = bind_rec decl l in
        Lletrec(List.map (subst_decl s l') decl, subst s l' body)
    | Lprim(p, args, loc) -> Lprim(p, subst_list s l args, loc)
    | Lswitch(arg, sw, loc,kind) ->
        Lswitch(subst s l arg,
                {sw with sw_consts = List.map (subst_case s l) sw.sw_consts;
                        sw_blocks = List.map (subst_case s l) sw.sw_blocks;
                        sw_failaction = subst_opt s l sw.sw_failaction; },
                loc,kind)
    | Lstringswitch (arg,cases,default,loc,kind) ->
        Lstringswitch
          (subst s l arg,
           List.map (subst_strcase s l) cases,
           subst_opt s l default,
           loc,kind)
    | Lstaticraise (i,args) ->  Lstaticraise (i, subst_list s l args)
    | Lstaticcatch(body, (id, params), handler, r, kind) ->
        let params, l' = bind_many params l in
        Lstaticcatch(subst s l body, (id, params),
                     subst s l' handler, r, kind)
    | Ltrywith(body, exn, duid, handler,kind) ->
        let exn, duid, l' = bind exn duid l in
        Ltrywith(subst s l body, exn, duid, subst s l' handler,kind)
    | Lifthenelse(e1, e2, e3,kind) ->
        Lifthenelse(subst s l e1, subst s l e2, subst s l e3,kind)
    | Lsequence(e1, e2) -> Lsequence(subst s l e1, subst s l e2)
    | Lwhile lw -> Lwhile { wh_cond = subst s l lw.wh_cond;
                            wh_body = subst s l lw.wh_body}
    | Lfor lf ->
        let for_id, for_duid, l' = bind lf.for_id lf.for_debug_uid l in
        Lfor {lf with for_id;
                      for_debug_uid = for_duid;
                      for_from = subst s l lf.for_from;
                      for_to = subst s l lf.for_to;
                      for_body = subst s l' lf.for_body}
    | Lassign(id, e) ->
        assert (not (Ident.Map.mem id s));
        let id = try Ident.Map.find id l with Not_found -> id in
        Lassign(id, subst s l e)
    | Lsend (k, met, obj, args, pos, mode, loc, layout, yielding) ->
        Lsend (k, subst s l met, subst s l obj, subst_list s l args,
               pos, mode, loc, layout, yielding)
    | Levent (lam, evt) ->
        let old_env = evt.lev_env in
        let env_updates =
          let find_in_old id =
            (* Looking up [id] might encounter locks, which we shouldn't apply
               as we are not using the values. But adding the value to [new_env]
               with the unlocked mode is just wrong. Therefore, we set the mode
               to be [max] for conservative soundness. [new_env] is only used
               for printing in debugger. *)
            let vd = Env.find_value (Path.Pident id) old_env in
            let vd = {vd with val_modalities = Mode.Modality.undefined} in
            let mode =
               Mode.With_regionality.max
               |> Mode.With_regionality.disallow_right
             in
            (vd, mode)
          in
          let rebind id id' new_env =
            match find_in_old id with
            | exception Not_found -> new_env
            | (vd, mode) -> Env.add_value_lazy ~mode id' vd new_env
          in
          let update_free id new_env =
            match find_in_old id with
            | exception Not_found -> new_env
            | vd_mode -> update_env id vd_mode new_env
          in
          Ident.Map.merge (fun id bound free ->
            match bound, free with
            | Some id', _ ->
                if Ident.equal id id' then None else Some (rebind id id')
            | None, Some _ -> Some (update_free id)
            | None, None -> None
          ) l s
        in
        let new_env =
          Ident.Map.fold (fun _id update env -> update env) env_updates old_env
        in
        Levent (subst s l lam, { evt with lev_env = new_env })
    | Lifused (id, e) ->
        let id = try Ident.Map.find id l with Not_found -> id in
        Lifused (id, subst s l e)
    | Lregion (e, layout) ->
        Lregion (subst s l e, layout)
    | Lexclave e ->
        Lexclave (subst s l e)
  and subst_list s l li = List.map (subst s l) li
  and subst_decl s l decl = { decl with def = subst_lfun s l decl.def }
  and subst_lfun s l lf =
    let params, l' = bind_params lf.params l in
    { lf with params; body = subst s l' lf.body }
  and subst_case s l (key, case) = (key, subst s l case)
  and subst_strcase s l (key, case) = (key, subst s l case)
  and subst_opt s l = function
    | None -> None
    | Some e -> Some (subst s l e)
  in
  { subst_lambda = (fun lam -> subst s Ident.Map.empty lam);
    subst_lfunction = (fun lfun -> subst_lfun s Ident.Map.empty lfun);
  }

let subst update_env ?freshen_bound_variables s =
  (build_substs update_env ?freshen_bound_variables s).subst_lambda

let build_renaming_subst idmap =
  let update_env oldid (vd, mode) env =
    let newid = Ident.Map.find oldid idmap in
    Env.add_value_lazy ~mode newid vd env
  in
  let s = Ident.Map.map (fun new_id -> Lvar new_id) idmap in
  build_substs update_env s

let rename idmap lam = (build_renaming_subst idmap).subst_lambda lam

let duplicate_function ?(rename = Ident.Map.empty) lfun =
  (build_substs
     (fun _ _ env -> env)
     ~freshen_bound_variables:true
     (Ident.Map.map (fun id -> Lvar id) rename)).subst_lfunction lfun

let map_lfunction f ({ kind; params; return; body = old_body; attr; loc;
                      mode; ret_mode; yielding } as lfunction) =
  let new_body = f old_body in
  if old_body == new_body
  then lfunction
  else { kind; params; return; body = new_body; attr; loc; mode; ret_mode;
         yielding }

let shallow_map ~tail ~non_tail:f lam =
  match lam with
  | Lvar _
  | Lmutvar _
  | Lconst _ -> lam
  | Lapply { ap_func = old_func; ap_args = old_args; ap_result_layout;
             ap_region_close; ap_mode; ap_yielding; ap_loc; ap_tailcall;
             ap_inlined; ap_specialised; ap_probe } ->
      let new_func = f old_func in
      let new_args = Misc.Stdlib.List.map_sharing f old_args in
      if old_func == new_func && old_args == new_args
      then lam
      else
        Lapply {
          ap_func = new_func;
          ap_args = new_args;
          ap_result_layout;
          ap_region_close;
          ap_mode;
          ap_yielding;
          ap_loc;
          ap_tailcall;
          ap_inlined;
          ap_specialised;
          ap_probe;
        }
  | Lkindinstantiate { kinst_func = old_func; kinst_args; kinst_result_layout;
                       kinst_mode; kinst_loc } ->
      let new_func = f old_func in
      if old_func == new_func
      then lam
      else
        Lkindinstantiate {
          kinst_func = new_func;
          kinst_args;
          kinst_result_layout;
          kinst_mode;
          kinst_loc;
        }
  | Linstantiate { ap_func = old_func; ap_args = old_args; ap_result_layout;
                   ap_region_close; ap_mode; ap_yielding; ap_loc; ap_tailcall;
                   ap_inlined; ap_specialised; ap_probe } ->
      let new_func = f old_func in
      let new_args = Misc.Stdlib.List.map_sharing f old_args in
      if old_func == new_func && old_args == new_args
      then lam
      else
        Linstantiate {
          ap_func = new_func;
          ap_args = new_args;
          ap_result_layout;
          ap_region_close;
          ap_mode;
          ap_yielding;
          ap_loc;
          ap_tailcall;
          ap_inlined;
          ap_specialised;
          ap_probe;
        }
  | Lfunction old_lfun ->
      let new_lfun = map_lfunction f old_lfun in
      if old_lfun == new_lfun then lam else Lfunction new_lfun
  | Lkindtemplate { ktmpl_params; ktmpl_body = old_body } ->
      let new_body = map_lfunction f old_body in
      if old_body == new_body
      then lam
      else
        Lkindtemplate {
          ktmpl_params;
          ktmpl_body = new_body
        }
  | Ltemplate old_lfun ->
      let new_lfun = map_lfunction f old_lfun in
      if old_lfun == new_lfun
      then lam
      else Ltemplate new_lfun
  | Llet (str, layout, v, v_duid, old_e1, old_e2) ->
      let new_e1 = f old_e1 in
      let new_e2 = tail old_e2 in
      if old_e1 == new_e1 && old_e2 == new_e2
      then lam
      else Llet (str, layout, v, v_duid, new_e1, new_e2)
  | Lmutlet (layout, v, v_duid, old_e1, old_e2) ->
      let new_e1 = f old_e1 in
      let new_e2 = tail old_e2 in
      if old_e1 == new_e1 && old_e2 == new_e2
      then lam
      else Lmutlet (layout, v, v_duid, new_e1, new_e2)
  | Lletrec (old_idel, old_e2) ->
      let new_idel =
        Misc.Stdlib.List.map_sharing
          (fun rb ->
            let new_def = map_lfunction f rb.def in
            if rb.def == new_def then rb else { rb with def = new_def })
          old_idel
      in
      let new_e2 = tail old_e2 in
      if old_idel == new_idel && old_e2 == new_e2
      then lam
      else Lletrec (new_idel, new_e2)
  | Lprim (Psequand as p, [old_l1; old_l2], loc)
  | Lprim (Psequor as p, [old_l1; old_l2], loc) ->
      let new_l1 = f old_l1 in
      let new_l2 = tail old_l2 in
      if old_l1 == new_l1 && old_l2 == new_l2
      then lam
      else Lprim (p, [new_l1; new_l2], loc)
  | Lprim (p, old_el, loc) ->
      let new_el = Misc.Stdlib.List.map_sharing f old_el in
      if old_el == new_el then lam else Lprim (p, new_el, loc)
  | Lswitch (old_e, old_sw, loc, layout) ->
      let new_e = f old_e in
      let map_cases cases =
        Misc.Stdlib.List.map_sharing
          (fun ((n, old_e) as case) ->
            let new_e = tail old_e in
            if old_e == new_e then case else (n, new_e))
          cases
      in
      let new_consts = map_cases old_sw.sw_consts in
      let new_blocks = map_cases old_sw.sw_blocks in
      let new_failaction =
        Misc.Stdlib.Option.map_sharing tail old_sw.sw_failaction
      in
      if old_e == new_e
         && old_sw.sw_consts == new_consts
         && old_sw.sw_blocks == new_blocks
         && old_sw.sw_failaction == new_failaction
      then lam
      else
        Lswitch (new_e,
                 { sw_numconsts = old_sw.sw_numconsts;
                   sw_consts = new_consts;
                   sw_numblocks = old_sw.sw_numblocks;
                   sw_blocks = new_blocks;
                   sw_failaction = new_failaction;
                 },
                 loc, layout)
  | Lstringswitch (old_e, old_sw, old_default, loc, layout) ->
      let new_e = f old_e in
      let new_sw =
        Misc.Stdlib.List.map_sharing
          (fun ((s, old_e) as case) ->
            let new_e = tail old_e in
            if old_e == new_e then case else (s, new_e))
          old_sw
      in
      let new_default =
        Misc.Stdlib.Option.map_sharing tail old_default
      in
      if old_e == new_e && old_sw == new_sw
         && old_default == new_default
      then lam
      else Lstringswitch (new_e, new_sw, new_default, loc, layout)
  | Lstaticraise (i, old_args) ->
      let new_args = Misc.Stdlib.List.map_sharing f old_args in
      if old_args == new_args then lam
      else Lstaticraise (i, new_args)
  | Lstaticcatch (old_body, id, old_handler, r, layout) ->
      let new_body = tail old_body in
      let new_handler = tail old_handler in
      if old_body == new_body && old_handler == new_handler
      then lam
      else Lstaticcatch (new_body, id, new_handler, r, layout)
  | Ltrywith (old_e1, v, duid, old_e2, layout) ->
      let new_e1 = f old_e1 in
      let new_e2 = tail old_e2 in
      if old_e1 == new_e1 && old_e2 == new_e2
      then lam
      else Ltrywith (new_e1, v, duid, new_e2, layout)
  | Lifthenelse (old_e1, old_e2, old_e3, layout) ->
      let new_e1 = f old_e1 in
      let new_e2 = tail old_e2 in
      let new_e3 = tail old_e3 in
      if old_e1 == new_e1 && old_e2 == new_e2 && old_e3 == new_e3
      then lam
      else Lifthenelse (new_e1, new_e2, new_e3, layout)
  | Lsequence (old_e1, old_e2) ->
      let new_e1 = f old_e1 in
      let new_e2 = tail old_e2 in
      if old_e1 == new_e1 && old_e2 == new_e2
      then lam
      else Lsequence (new_e1, new_e2)
  | Lwhile old_lw ->
      let new_cond = f old_lw.wh_cond in
      let new_body = f old_lw.wh_body in
      if old_lw.wh_cond == new_cond && old_lw.wh_body == new_body
      then lam
      else Lwhile { wh_cond = new_cond; wh_body = new_body }
  | Lfor old_lf ->
      let new_from = f old_lf.for_from in
      let new_to = f old_lf.for_to in
      let new_body = f old_lf.for_body in
      if old_lf.for_from == new_from
         && old_lf.for_to == new_to
         && old_lf.for_body == new_body
      then lam
      else
        Lfor { old_lf with for_from = new_from;
                            for_to = new_to;
                            for_body = new_body }
  | Lassign (v, old_e) ->
      let new_e = f old_e in
      if old_e == new_e then lam else Lassign (v, new_e)
  | Lsend (k, old_m, old_o, old_el, pos, mode, loc, layout, yielding) ->
      let new_m = f old_m in
      let new_o = f old_o in
      let new_el = Misc.Stdlib.List.map_sharing f old_el in
      if old_m == new_m && old_o == new_o && old_el == new_el
      then lam
      else Lsend (k, new_m, new_o, new_el, pos, mode, loc, layout, yielding)
  | Levent (old_l, ev) ->
      let new_l = tail old_l in
      if old_l == new_l then lam else Levent (new_l, ev)
  | Lifused (v, old_e) ->
      let new_e = tail old_e in
      if old_e == new_e then lam else Lifused (v, new_e)
  | Lregion (old_e, layout) ->
      let new_e = f old_e in
      if old_e == new_e then lam else Lregion (new_e, layout)
  | Lexclave old_e ->
      let new_e = tail old_e in
      if old_e == new_e then lam else Lexclave new_e

let map f =
  let rec g lam = f (shallow_map ~tail:g ~non_tail:g lam) in
  g

(* To let-bind expressions to variables *)

let bind_with_layout str (var, duid, layout) exp body =
  match exp with
    Lvar var' when Ident.same var var' -> body
  | _ -> Llet(str, layout, var, duid, exp, body)

let raise_kind = function
  | Raise_regular -> "raise"
  | Raise_reraise -> "reraise"
  | Raise_notrace -> "raise_notrace"

let merge_inline_attributes attr1 attr2 =
  match attr1, attr2 with
  | Default_inline, _ -> Some attr2
  | _, Default_inline -> Some attr1
  | _, _ ->
    if attr1 = attr2 then Some attr1
    else None

let max_arity () =
  if Clflags.target_is_native () then 126 else max_int
  (* 126 = 127 (the maximal number of parameters supported in C--)
           - 1 (the hidden parameter containing the environment) *)

let find_exact_application kind ~arity args =
  match kind with
  | Curried _ ->
      if arity <> List.length args
      then None
      else Some args
  | Tupled ->
      begin match args with
      | [Lprim(Pmakeblock _, tupled_args, _)] ->
          if arity <> List.length tupled_args
          then None
          else Some tupled_args
      | [Lconst(Const_block (_, const_args))] ->
          if arity <> List.length const_args
          then None
          else Some (List.map (fun cst -> Lconst cst) const_args)
      (* CR layouts-mixed-tuplify: this should support [Const_mixed_block] once
         there is proper support for mixed tupled functions *)
      | _ -> None
      end

let reset () =
  Static_label.reset static_label_sequence

type alloc_mode =
| Stack
| Heap

let alloc_mode_of_primitive_description (p : external_call_description) =
  if not Config.stack_allocation then
    if p.prim_alloc then Some Heap else None
  else
    match p.prim_native_repr_res with
    | Prim_local, _ ->
      (* For primitives that might allocate locally, [p.prim_alloc] just says
         whether [caml_c_call] is required, without telling us anything
         about local allocation.  (However if [p.prim_alloc = false] we
         do actually know that the primitive does not allocate on the heap.) *)
      Some Stack
    | (Prim_global | Prim_poly), _ ->
      (* For primitives that definitely do not allocate locally,
         [p.prim_alloc = false] actually tells us that the primitive does
         not allocate at all.

         No external call that is [Prim_poly] may allocate locally.
      *)
      if p.prim_alloc then Some Heap else None

let locality_mode_of_primitive_description (p : external_call_description) =
  match alloc_mode_of_primitive_description p with
  | Some Stack -> Some alloc_local
  | Some Heap -> Some alloc_heap
  | None -> None

let return_mode_of_primitive_description (p : external_call_description) =
  match alloc_mode_of_primitive_description p with
  | Some Stack -> Some maybe_alloc_stack
  | Some Heap -> Some not_alloc_stack
  | None -> None

let project_from_mixed_block_shape
    : 'a. 'a mixed_block_element array -> path:int list
          -> 'a mixed_block_element
    = fun shape ~path ->
  match path with
  | [] ->
    Misc.fatal_error "project_from_mixed_block_shape: path must be non-empty"
  | field :: path ->
    (* Perform the initial projection to identify which boxed field is
       requested. *)
    if field < 0 || field >= Array.length shape
    then
      Misc.fatal_errorf
        "project_from_mixed_block_shape: field index %d out of bounds for \
         shape of %d elements"
        field (Array.length shape);
    let element = shape.(field) in
    (* Now follow the path through any unboxed product nodes. *)
    let rec project_from_mixed_block_element_by_path element path =
      match path with
      | [] ->
        (* End of path reached. *)
        element
      | field :: path -> (
        (* Path still continuing: we must be at an unboxed product node.
           Extract the relevant projection and continue. *)
        match element with
        | Product shape ->
          if field < 0 || field >= Array.length shape
          then
            Misc.fatal_errorf
              "project_from_mixed_block_element: field index %d out of bounds \
               for (nested) shape of %d elements"
              field (Array.length shape);
          project_from_mixed_block_element_by_path shape.(field) path
        | Value _ | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32
        | Bits64 | Word | Untagged_immediate | Vec128 | Vec256 | Vec512 | Mask
        | Void | Splice_variable _ ->
          Misc.fatal_error "project_from_mixed_block_element: path too long \
            for mixed block shape")
    in
    project_from_mixed_block_element_by_path element path

let mixed_block_projection_may_allocate shape ~path =
  let rec allocates element =
    match element with
    | Float_boxed mode -> Some mode
    | Value _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64 | Word
    | Untagged_immediate | Vec128 | Vec256 | Vec512 | Mask | Void -> None
    | Product shape ->
      Array.fold_left (fun alloc_mode element ->
          let alloc_mode' = allocates element in
          match alloc_mode, alloc_mode' with
          | None, None -> None
          | Some alloc_mode, None | None, Some alloc_mode -> Some alloc_mode
          | Some alloc_mode, Some alloc_mode' ->
            Some (join_locality_mode alloc_mode alloc_mode'))
        None shape
    (* CR layout poly: "At worst" this allocates on the stack because it'll be a
       Float_boxed. This should probably be computed after slambda eval, but
       it's currently used by transl. *)
    | Splice_variable _ -> Some alloc_local
  in
  allocates (project_from_mixed_block_shape shape ~path)

(* Changes to this function may also require changes in Flambda 2 (e.g.
   closure_conversion.ml). *)
let primitive_may_allocate : primitive -> locality_mode option = function
  | Pscalar op ->
    (match (Scalar.Operation.info op).result with
     | Naked _ -> None
     | Value (Integral (Taggable (Int8 | Int16 | Int))) -> None
     | Value (Integral (Boxable (Int32 mode | Int64 mode | Nativeint mode))
             | Floating (Float64 mode | Float32 mode)) -> Some mode)
  | Pphys_equal _
  | Pbytes_to_string | Pbytes_of_string
  | Parray_to_iarray | Parray_of_iarray
  | Pignore -> None
  | Pgetglobal _ | Pgetpredef _ -> None
  | Pmakeblock (_, _, _, m) -> Some m
  | Pmakefloatblock (_, m) -> Some m
  | Pmakeufloatblock (_, m) -> Some m
  | Pmakelazyblock _ -> Some alloc_heap
  | Pfield _ | Pfield_computed _ | Psetfield _ | Psetfield_computed _ -> None
  | Pfloatfield (_, _, m) -> Some m
  | Pufloatfield _ -> None
  | Pmixedfield (path, shape, _) ->
    mixed_block_projection_may_allocate shape ~path
  | Psetfloatfield _ -> None
  | Psetufloatfield _ -> None
  | Psetmixedfield _ -> None
  | Pduprecord _ -> Some alloc_heap
  | Pmake_unboxed_product _ | Punboxed_product_field _ -> None
  | Pccall p -> locality_mode_of_primitive_description p
  | Praise _ -> None
  | Psequor | Psequand | Pnot
  | Poffsetref _ -> None
  | Pstringlength | Pstringrefu  | Pstringrefs
  | Pbyteslength | Pbytesrefu | Pbytessetu | Pbytesrefs | Pbytessets -> None
  | Pmakearray (_, _, m) -> Some m
  | Pmakearray_dynamic (_, m, _) -> Some m
  | Pduparray _ -> Some alloc_heap
  | Parraylength _ -> None
  | Parrayblit _
  | Parraysetu _ | Parraysets _
  | Parrayrefu ((Pvaluearray_ref _
      | Punboxedfloatarray_ref _ | Punboxedoruntaggedintarray_ref _
      | Punboxedvectorarray_ref _ | Punboxedmaskarray_ref
      | Pgcscannableproductarray_ref _
      | Pgcignorableproductarray_ref _), _, _)
  | Parrayrefs ((Pvaluearray_ref _
      | Punboxedfloatarray_ref _ | Punboxedoruntaggedintarray_ref _
      | Punboxedvectorarray_ref _ | Punboxedmaskarray_ref
      | Pgcscannableproductarray_ref _
      | Pgcignorableproductarray_ref _), _, _) -> None
  | Parrayrefu ((Pgenarray_ref m | Pfloatarray_ref m), _, _)
  | Parrayrefs ((Pgenarray_ref m | Pfloatarray_ref m), _, _) -> Some m
  | Parrayrefu (Punspecializedarray_ref _, _, _)
  | Parrayrefs (Punspecializedarray_ref _, _, _) ->
    Misc.fatal_error "Lambda.primitive_may_allocate: Punspecializedarray_ref"
  | Pisint _ | Pisnull | Pisout -> None
  | Pbigarrayset _ | Pbigarraydim _ -> None
  | Pbigarrayref (_, _, _, _) ->
     (* Boxes arising from Bigarray access are always Alloc_heap *)
     Some alloc_heap
  | Pstring_load_i8 _ | Pstring_load_i16 _ | Pstring_load_16 _
  | Pbytes_load_i8 _ | Pbytes_load_i16 _ | Pbytes_load_16 _ -> None
  | Pstring_load_32 { mode = m; boxed = true; _ }
  | Pbytes_load_32 { mode = m; boxed = true; _ }
  | Pstring_load_f32 { mode = m; boxed = true; _ }
  | Pbytes_load_f32 { mode = m; boxed = true; _ }
  | Pstring_load_64 { mode = m; boxed = true; _ }
  | Pbytes_load_64 { mode = m; boxed = true; _ }
  | Pstring_load_vec { mode = m; boxed = true; _ }
  | Pbytes_load_vec { mode = m; boxed = true; _ }
  | Pstring_load_mask { mode = m; boxed = true; _ }
  | Pbytes_load_mask { mode = m; boxed = true; _ }
  | Pfloatarray_load_vec { mode = m; boxed = true; _ }
  | Pint_array_load_vec { mode = m; boxed = true; _ }
  | Punboxed_float_array_load_vec { mode = m; boxed = true; _ }
  | Punboxed_float32_array_load_vec { mode = m; boxed = true; _ }
  | Puntagged_int8_array_load_vec { mode = m; boxed = true; _ }
  | Puntagged_int16_array_load_vec { mode = m; boxed = true; _ }
  | Punboxed_int32_array_load_vec { mode = m; boxed = true; _ }
  | Punboxed_int64_array_load_vec { mode = m; boxed = true; _ }
  | Punboxed_nativeint_array_load_vec { mode = m; boxed = true; _ }
  | Pget_header m -> Some m
  | Pstring_load_32 { boxed = false; _ }
  | Pstring_load_f32 { boxed = false; _ }
  | Pstring_load_64 { boxed = false; _ }
  | Pstring_load_vec { boxed = false; _ }
  | Pstring_load_mask { boxed = false; _ }
  | Pbytes_load_32 { boxed = false; _ }
  | Pbytes_load_f32 { boxed = false; _ }
  | Pbytes_load_64 { boxed = false; _ }
  | Pbytes_load_vec { boxed = false; _ }
  | Pbytes_load_mask { boxed = false; _ }
  | Pfloatarray_load_vec { boxed = false; _ }
  | Pint_array_load_vec { boxed = false; _ }
  | Punboxed_float_array_load_vec { boxed = false; _ }
  | Punboxed_float32_array_load_vec { boxed = false; _ }
  | Puntagged_int8_array_load_vec { boxed = false; _ }
  | Puntagged_int16_array_load_vec { boxed = false; _ }
  | Punboxed_int32_array_load_vec { boxed = false; _ }
  | Punboxed_int64_array_load_vec { boxed = false; _ }
  | Punboxed_nativeint_array_load_vec { boxed = false; _ } -> None
  | Pbytes_set_8 _ | Pbytes_set_16 _ | Pbytes_set_32 _ | Pbytes_set_f32 _
  | Pbytes_set_64 _ | Pbytes_set_vec _ | Pbytes_set_mask _ -> None
  | Pbigstring_load_i8 _ | Pbigstring_load_i16 _ | Pbigstring_load_16 _ -> None
  | Pbigstring_load_32 { mode = m; boxed = true; _ }
  | Pbigstring_load_f32 { mode = m; boxed = true; _ }
  | Pbigstring_load_64 { mode = m; boxed = true; _ }
  | Pbigstring_load_vec { mode = m; boxed = true; _ }
  | Pbigstring_load_mask { mode = m; boxed = true; _ } -> Some m
  | Pbigstring_load_32 { boxed = false; _ }
  | Pbigstring_load_f32 { boxed = false; _ }
  | Pbigstring_load_64 { boxed = false; _ }
  | Pbigstring_load_vec { boxed = false; _ }
  | Pbigstring_load_mask { boxed = false; _ } -> None
  | Pbigstring_set_8 _ | Pbigstring_set_16 _ | Pbigstring_set_32 _
  | Pbigstring_set_f32 _ | Pbigstring_set_64 _ | Pbigstring_set_vec _
  | Pbigstring_set_mask _
  | Pfloatarray_set_vec _ | Pint_array_set_vec _
  | Punboxed_float_array_set_vec _ | Punboxed_float32_array_set_vec _
  | Puntagged_int8_array_set_vec _ | Puntagged_int16_array_set_vec _
  | Punboxed_int32_array_set_vec _ | Punboxed_int64_array_set_vec _
  | Punboxed_nativeint_array_set_vec _ -> None
  | Pctconst _ -> None
  | Pint_as_pointer m -> Some m
  | Popaque _ -> None
  | Pprobe_is_enabled _ -> None
  | Pobj_dup -> Some alloc_heap
  | Pobj_magic _ -> None
  | Punbox_vector _ -> None
  | Pbox_vector (_, m) -> Some m
  | Punbox_mask -> None
  | Pbox_mask m -> Some m
  | Punbox_unit -> None
  | Pbox (_, m) -> Some m
  | Pjoin_vec256 | Psplit_vec256 ->
    (* Aborts in bytecode, unboxed in native code *)
    None
  | Pwith_stack | Pwith_stack_preemptible
  | Pcontinue | Pdiscontinue | Pdiscontinue_with_backtrace
  | Pperform | Preperform
    (* CR mshinwell: check *)
  | Ppoll ->
    Some alloc_heap
  | Pcpu_relax -> if Config.poll_insertion then None else Some alloc_heap
  | Patomic_load_field _
  | Patomic_load_mixed_field _
  | Patomic_set_field _
  | Patomic_set_mixed_field _
  | Patomic_exchange_field _
  | Patomic_compare_exchange_field _
  | Patomic_compare_set_field _
  | Patomic_fetch_add_field
  | Patomic_add_field
  | Patomic_sub_field
  | Patomic_land_field
  | Patomic_lor_field
  | Patomic_lxor_field
  | Patomic_load_idx _
  | Patomic_set_idx _
  | Patomic_exchange_idx _
  | Patomic_compare_exchange_idx _
  | Patomic_compare_set_idx _
  | Patomic_fetch_add_idx
  | Patomic_add_idx
  | Patomic_sub_idx
  | Patomic_land_idx
  | Patomic_lor_idx
  | Patomic_lxor_idx
  | Pdls_get
  | Ptls_get
  | Pdomain_index
  | Pthread_self_id
  | Preinterpret_unboxed_int64_as_tagged_int63
  | Preinterpret_boxed_vector_as_tuple _
  | Preinterpret_tuple_as_boxed_vector _
  | Preinterpret_boxed_mask_as_tuple | Preinterpret_tuple_as_boxed_mask
  | Parray_element_size_in_bytes _
  | Pget_idx _ | Pset_idx _
  | Pget_ptr _ | Pset_ptr _
  | Pget_ext_ptr _ | Pset_ext_ptr _
  | Ppeek _ | Ppoke _ ->
    None
  | Pmake_idx_field _
  | Pmake_idx_mixed_field _
  | Pmake_idx_array _
  | Pidx_deepen _
  | Preinterpret_tagged_int63_as_unboxed_int64
  | Punbox _ ->
    if Clflags.target_is_native () then None
    else
      (* We don't provide a locally-allocating version of this primitive
         since it would only apply to bytecode, and code requiring performance
         at a level where these primitives are necessary is very likely going
         to be native. *)
      Some alloc_heap

let primitive_can_raise prim =
  match prim with
  | Pscalar op -> (Scalar.Operation.info op).can_raise
  | Pphys_equal (Eq | Noteq) -> false
  | Pccall _ | Praise _ | Parrayrefs _ | Parraysets _
  | Pstringrefs | Pbytesrefs | Pbytessets
  | Pstring_load_i8 { unsafe = false; _ }
  | Pstring_load_i16 { unsafe = false; _ }
  | Pstring_load_16 { unsafe = false; _ }
  | Pstring_load_32 { unsafe = false; _ }
  | Pstring_load_f32 { unsafe = false; _ }
  | Pstring_load_64 { unsafe = false; _ }
  | Pstring_load_vec { unsafe = false; _ }
  | Pstring_load_mask { unsafe = false; _ }
  | Pbytes_load_i8 { unsafe = false; _ }
  | Pbytes_load_i16 { unsafe = false; _ }
  | Pbytes_load_16 { unsafe = false; _ }
  | Pbytes_load_32 { unsafe = false; _ }
  | Pbytes_load_f32 { unsafe = false; _ }
  | Pbytes_load_64 { unsafe = false; _ }
  | Pbytes_load_vec { unsafe = false; _ }
  | Pbytes_load_mask { unsafe = false; _ }
  | Pbytes_set_8 { unsafe = false; index_kind = _ }
  | Pbytes_set_16 { unsafe = false; index_kind = _ }
  | Pbytes_set_32 { unsafe = false; index_kind = _; boxed = _ }
  | Pbytes_set_f32 { unsafe = false; index_kind = _; boxed = _ }
  | Pbytes_set_64 { unsafe = false; index_kind = _; boxed = _ }
  | Pbytes_set_vec { unsafe = false; _ }
  | Pbytes_set_mask { unsafe = false; _ }
  | Pbigstring_load_i8 { unsafe = false; index_kind = _ }
  | Pbigstring_load_i16 { unsafe = false; index_kind = _ }
  | Pbigstring_load_16 { unsafe = false; index_kind = _ }
  | Pbigstring_load_32 { unsafe = false; index_kind = _; mode = _; boxed = _ }
  | Pbigstring_load_f32 { unsafe = false; index_kind = _; mode = _; boxed = _ }
  | Pbigstring_load_64 { unsafe = false; index_kind = _; mode = _; boxed = _ }
  | Pbigstring_load_vec { checks = Some _; _ }
  | Pbigstring_load_mask { unsafe = false; _ }
  | Pbigstring_set_8 { unsafe = false; index_kind = _ }
  | Pbigstring_set_16 { unsafe = false; index_kind = _ }
  | Pbigstring_set_32 { unsafe = false; index_kind = _; boxed = _ }
  | Pbigstring_set_f32 { unsafe = false; index_kind = _; boxed = _ }
  | Pbigstring_set_64 { unsafe = false; index_kind = _; boxed = _ }
  | Pbigstring_set_vec { checks = Some _; _ }
  | Pbigstring_set_mask { unsafe = false; _ }
  | Pfloatarray_load_vec { unsafe = false; _ }
  | Pint_array_load_vec { unsafe = false; _ }
  | Punboxed_float_array_load_vec { unsafe = false; _ }
  | Punboxed_float32_array_load_vec { unsafe = false; _ }
  | Puntagged_int8_array_load_vec { unsafe = false; _ }
  | Puntagged_int16_array_load_vec { unsafe = false; _ }
  | Punboxed_int32_array_load_vec { unsafe = false; _ }
  | Punboxed_int64_array_load_vec { unsafe = false; _ }
  | Punboxed_nativeint_array_load_vec { unsafe = false; _ }
  | Pfloatarray_set_vec { unsafe = false; _ }
  | Pint_array_set_vec { unsafe = false; _ }
  | Punboxed_float_array_set_vec { unsafe = false; _ }
  | Punboxed_float32_array_set_vec { unsafe = false; _ }
  | Puntagged_int8_array_set_vec { unsafe = false; _ }
  | Puntagged_int16_array_set_vec { unsafe = false; _ }
  | Punboxed_int32_array_set_vec { unsafe = false; _ }
  | Punboxed_int64_array_set_vec { unsafe = false; _ }
  | Punboxed_nativeint_array_set_vec { unsafe = false; _ }
  | Pbigarrayref (false, _, _, _)
  | Pbigarrayset (false, _, _, _)
  | Parrayblit _ | Pmakearray_dynamic _
  (* These bigarray primitives are translated into c-calls which may raise even
     if the unsafe flag is true *)
  | Pbigarrayref (_, _, Pbigarray_unknown, _)
  | Pbigarrayset (_, _, Pbigarray_unknown, _)
  | Pbigarrayref (_, _, _, Pbigarray_unknown_layout)
  | Pbigarrayset (_, _, _, Pbigarray_unknown_layout) ->
    true
  | Pbytes_to_string | Pbytes_of_string | Parray_of_iarray | Parray_to_iarray
  | Pignore | Pgetglobal _ | Pgetpredef _ | Pmakeblock _
  | Pmakefloatblock _ | Pfield _ | Pfield_computed _ | Psetfield _
  | Psetfield_computed _ | Pfloatfield _ | Psetfloatfield _ | Pduprecord _
  | Pmakeufloatblock _ | Pufloatfield _ | Psetufloatfield _ | Psequand | Psequor
  | Pmakelazyblock _
  | Pmixedfield _ | Psetmixedfield _ | Pnot
  | Poffsetref _
  | Pstringlength | Pstringrefu | Pbyteslength | Pbytesrefu | Pbytessetu
  | Pmakearray _ | Pduparray _ | Parraylength _ | Parrayrefu _ | Parraysetu _
  | Pisint _ | Pisout | Pisnull
  | Pbigarraydim _
  | Pbigarrayref
      ( true,
        _,
        ( Pbigarray_float16 | Pbigarray_float32 | Pbigarray_float32_t
        | Pbigarray_float64 | Pbigarray_sint8 | Pbigarray_uint8
        | Pbigarray_sint16 | Pbigarray_uint16 | Pbigarray_int32
        | Pbigarray_int64 | Pbigarray_caml_int | Pbigarray_native_int
        | Pbigarray_complex32 | Pbigarray_complex64 ),
        _ )
  | Pbigarrayset
      ( true,
        _,
        ( Pbigarray_float16 | Pbigarray_float32 | Pbigarray_float32_t
        | Pbigarray_float64 | Pbigarray_sint8 | Pbigarray_uint8
        | Pbigarray_sint16 | Pbigarray_uint16 | Pbigarray_int32
        | Pbigarray_int64 | Pbigarray_caml_int | Pbigarray_native_int
        | Pbigarray_complex32 | Pbigarray_complex64 ),
        (Pbigarray_c_layout | Pbigarray_fortran_layout) )
  | Pstring_load_i8 { unsafe = true; _ }
  | Pstring_load_i16 { unsafe = true; _ }
  | Pstring_load_16 { unsafe = true; _ }
  | Pstring_load_32 { unsafe = true; _ }
  | Pstring_load_f32 { unsafe = true; _ }
  | Pstring_load_64 { unsafe = true; _ }
  | Pstring_load_vec { unsafe = true; _ }
  | Pstring_load_mask { unsafe = true; _ }
  | Pbytes_load_i8 { unsafe = true; _ }
  | Pbytes_load_i16 { unsafe = true; _ }
  | Pbytes_load_16 { unsafe = true; _ }
  | Pbytes_load_32 { unsafe = true; _ }
  | Pbytes_load_f32 { unsafe = true; _ }
  | Pbytes_load_64 { unsafe = true; _ }
  | Pbytes_load_vec { unsafe = true; _ }
  | Pbytes_load_mask { unsafe = true; _ }
  | Pbytes_set_8 { unsafe = true; index_kind = _ }
  | Pbytes_set_16 { unsafe = true; index_kind = _ }
  | Pbytes_set_32 { unsafe = true; index_kind = _; boxed = _ }
  | Pbytes_set_f32 { unsafe = true; index_kind = _; boxed = _ }
  | Pbytes_set_64 { unsafe = true; index_kind = _; boxed = _ }
  | Pbytes_set_vec { unsafe = true; _ }
  | Pbytes_set_mask { unsafe = true; _ }
  | Pbigstring_load_i8 { unsafe = true; index_kind = _ }
  | Pbigstring_load_i16 { unsafe = true; index_kind = _ }
  | Pbigstring_load_16 { unsafe = true; index_kind = _ }
  | Pbigstring_load_32 { unsafe = true; index_kind = _; mode = _; boxed = _ }
  | Pbigstring_load_f32 { unsafe = true; index_kind = _; mode = _; boxed = _ }
  | Pbigstring_load_64 { unsafe = true; index_kind = _; mode = _; boxed = _ }
  | Pbigstring_load_vec { checks = None; _ }
  | Pbigstring_load_mask { unsafe = true; _ }
  | Pbigstring_set_8 { unsafe = true; _ }
  | Pbigstring_set_16 { unsafe = true; _ }
  | Pbigstring_set_32 { unsafe = true; index_kind = _; boxed = _ }
  | Pbigstring_set_f32 { unsafe = true; index_kind = _; boxed = _ }
  | Pbigstring_set_64 { unsafe = true; index_kind = _; boxed = _ }
  | Pbigstring_set_vec { checks = None; _ }
  | Pbigstring_set_mask { unsafe = true; _ }
  | Pfloatarray_load_vec { unsafe = true; _ }
  | Pint_array_load_vec { unsafe = true; _ }
  | Punboxed_float_array_load_vec { unsafe = true; _ }
  | Punboxed_float32_array_load_vec { unsafe = true; _ }
  | Puntagged_int8_array_load_vec { unsafe = true; _ }
  | Puntagged_int16_array_load_vec { unsafe = true; _ }
  | Punboxed_int32_array_load_vec { unsafe = true; _ }
  | Punboxed_int64_array_load_vec { unsafe = true; _ }
  | Punboxed_nativeint_array_load_vec { unsafe = true; _ }
  | Pfloatarray_set_vec { unsafe = true; _ }
  | Pint_array_set_vec { unsafe = true; _ }
  | Punboxed_float_array_set_vec { unsafe = true; _ }
  | Punboxed_float32_array_set_vec { unsafe = true; _ }
  | Puntagged_int8_array_set_vec { unsafe = true; _ }
  | Puntagged_int16_array_set_vec { unsafe = true; _ }
  | Punboxed_int32_array_set_vec { unsafe = true; _ }
  | Punboxed_int64_array_set_vec { unsafe = true; _ }
  | Punboxed_nativeint_array_set_vec { unsafe = true; _ }
  | Pctconst _ | Pint_as_pointer _ | Popaque _
  | Pprobe_is_enabled _ | Pobj_dup | Pobj_magic _
  | Pbox_vector (_, _) | Punbox_vector _
  | Pbox_mask _ | Punbox_mask
  | Pjoin_vec256 | Psplit_vec256
  | Punbox_unit | Pmake_unboxed_product _
  | Punboxed_product_field _ | Pget_header _ ->
    false
  | Patomic_exchange_field _ | Patomic_compare_exchange_field _
  | Patomic_compare_set_field _ | Patomic_fetch_add_field  | Patomic_add_field
  | Patomic_sub_field  | Patomic_land_field | Patomic_lor_field
  | Patomic_lxor_field  | Patomic_load_field _ | Patomic_load_mixed_field _
  | Patomic_set_field _ | Patomic_set_mixed_field _
  | Patomic_load_idx _ | Patomic_set_idx _
  | Patomic_exchange_idx _ | Patomic_compare_exchange_idx _
  | Patomic_compare_set_idx _ | Patomic_fetch_add_idx | Patomic_add_idx
  | Patomic_sub_idx | Patomic_land_idx | Patomic_lor_idx | Patomic_lxor_idx ->
    false
  | Pwith_stack | Pwith_stack_preemptible
  | Pperform | Pcontinue | Pdiscontinue
  | Pdiscontinue_with_backtrace
  | Preperform -> true (* XXX! *)
  | Pdls_get | Ptls_get | Pdomain_index | Pthread_self_id | Ppoll | Pcpu_relax
  | Preinterpret_tagged_int63_as_unboxed_int64
  | Preinterpret_unboxed_int64_as_tagged_int63
  | Preinterpret_boxed_vector_as_tuple _
  | Preinterpret_tuple_as_boxed_vector _
  | Preinterpret_boxed_mask_as_tuple | Preinterpret_tuple_as_boxed_mask
  | Parray_element_size_in_bytes _
  | Pmake_idx_field _ | Pmake_idx_mixed_field _ | Pmake_idx_array _
  | Pidx_deepen _
  | Pget_idx _ | Pset_idx _
  | Pget_ptr _ | Pset_ptr _
  | Pget_ext_ptr _ | Pset_ext_ptr _
  | Ppeek _ | Ppoke _ | Pbox _ | Punbox _ ->
    false

let constant_layout: constant -> layout = function
  | Const_int _ | Const_int8 _ | Const_int16 _ | Const_char _ ->
    layout_of_scannable_class tagged_int_class
  | Const_string _ -> layout_any_non_null_value
  | Const_int32 _ -> non_null_value (Pboxedintval Boxed_int32)
  | Const_int64 _ -> non_null_value (Pboxedintval Boxed_int64)
  | Const_nativeint _ -> non_null_value (Pboxedintval Boxed_nativeint)
  | Const_untagged_int _ -> Punboxed_or_untagged_integer Untagged_int
  | Const_untagged_int8 _ | Const_untagged_uint8 _ | Const_untagged_char _ ->
    Punboxed_or_untagged_integer Untagged_int8
  | Const_untagged_int16 _ | Const_untagged_uint16 _ ->
    Punboxed_or_untagged_integer Untagged_int16
  | Const_unboxed_int32 _ | Const_unboxed_uint32 _ ->
    Punboxed_or_untagged_integer Unboxed_int32
  | Const_unboxed_int64 _ | Const_unboxed_uint64 _ ->
    Punboxed_or_untagged_integer Unboxed_int64
  | Const_unboxed_nativeint _ | Const_unboxed_unativeint _ ->
    Punboxed_or_untagged_integer Unboxed_nativeint
  | Const_float _ -> non_null_value (Pboxedfloatval Boxed_float64)
  | Const_float32 _ -> non_null_value (Pboxedfloatval Boxed_float32)
  | Const_unboxed_float _ -> Punboxed_float Unboxed_float64
  | Const_unboxed_float32 _ -> Punboxed_float Unboxed_float32

let structured_constant_layout = function
  | Const_base const -> constant_layout const
  | Const_mixed_block _ | Const_block _ | Const_immstring _ ->
    layout_any_non_null_value
  | Const_float_array _ | Const_float_block _ ->
    non_null_value (Parrayval Pfloatarray)
  | Const_null -> Pvalue generic_value

let rec layout_of_const_sort (c : Jkind.Sort.Const.t) : layout =
  match c with
  | Base Scannable -> layout_any_value
  | Base Float64 -> layout_unboxed_float Unboxed_float64
  | Base Float32 -> layout_unboxed_float Unboxed_float32
  | Base Word -> layout_unboxed_nativeint
  | Base Bits8 -> layout_unboxed_int8
  | Base Bits16 -> layout_unboxed_int16
  | Base Bits32 -> layout_unboxed_int32
  | Base Bits64 -> layout_unboxed_int64
  | Base Untagged_immediate -> layout_unboxed_int Untagged_int
  | Base Vec128 -> layout_unboxed_vector Unboxed_vec128
  | Base Vec256 -> layout_unboxed_vector Unboxed_vec256
  | Base Vec512 -> layout_unboxed_vector Unboxed_vec512
  | Base Mask -> layout_unboxed_mask
  | Base Void -> layout_void
  | Product sorts ->
    layout_unboxed_product (List.map layout_of_const_sort sorts)
  | Addressable sort ->
    (* Addressability does not affect the non-boxed representation *)
    layout_of_const_sort sort
  | Univar _ ->
    Misc.fatal_error "layout_of_const_sort: unexpected univar"
  | Genvar var -> Psplicevar (Layout_ident.of_sort_var var)

let layout_of_extern_repr : extern_repr -> _ = function
  | Unboxed_vector v -> layout_boxed_vector v
  | Unboxed_mask -> layout_boxed_mask
  | Unboxed_float bf -> layout_boxed_float bf
  | Unboxed_or_untagged_integer
      (Untagged_int | Untagged_int8 | Untagged_int16) ->
    layout_int
  | Unboxed_or_untagged_integer Unboxed_int64 ->
    layout_boxed_int Boxed_int64
  | Unboxed_or_untagged_integer Unboxed_int32 ->
    layout_boxed_int Boxed_int32
  | Unboxed_or_untagged_integer Unboxed_nativeint ->
    layout_boxed_int Boxed_nativeint
  | Same_as_ocaml_repr s | Unpacked_product s -> layout_of_const_sort s
  | Raw_pointer ->
    layout_of_const_sort Jkind.Sort.Const.(product [scannable; bits64])

let extern_repr_involves_unboxed_products_or_void extern_repr =
  match extern_repr with
  | Same_as_ocaml_repr (Product _ | Base Void)
  | Unpacked_product _ ->
    true
  | Same_as_ocaml_repr (Base _)
  | Same_as_ocaml_repr (Addressable _)
  | Unboxed_vector _ | Unboxed_mask | Unboxed_float _
  | Unboxed_or_untagged_integer _ | Raw_pointer ->
    false
  | Same_as_ocaml_repr (Univar _) ->
    Misc.fatal_error
      "extern_repr_involves_unboxed_products_or_void: unexpected univar"
  | Same_as_ocaml_repr (Genvar _) ->
    Misc.fatal_error
      "extern_repr_involves_unboxed_products_or_void: unexpected genvar"

let strip_locality_mode shape =
  let rec strip_elt elt =
    match elt with
    | Float_boxed _ -> Float_boxed ()
    | Product elts -> Product (Array.map strip_elt elts)
    | Value vk -> Value vk
    | Float64 -> Float64
    | Float32 -> Float32
    | Bits8 -> Bits8
    | Bits16 -> Bits16
    | Bits32 -> Bits32
    | Bits64 -> Bits64
    | Vec128 -> Vec128
    | Vec256 -> Vec256
    | Vec512 -> Vec512
    | Mask -> Mask
    | Word -> Word
    | Untagged_immediate -> Untagged_immediate
    | Void -> Void
    | Splice_variable id -> Splice_variable id
  in
  Array.map strip_elt shape

let rec layout_of_scannable_kinds kinds =
  Punboxed_product (List.map layout_of_scannable_kind kinds)

and layout_of_scannable_kind = function
  | Pvalue_scannable cls -> layout_of_scannable_class cls
  | Pproduct_scannable kinds -> layout_of_scannable_kinds kinds

let rec layout_of_ignorable_kinds kinds =
  Punboxed_product (List.map layout_of_ignorable_kind kinds)

and layout_of_ignorable_kind = function
  | Pvalue_ignorable cls ->
    layout_of_scannable_class (cls :> Scannable.Class.t)
  | Punboxedfloat_ignorable f -> layout_unboxed_float f
  | Punboxedvector_ignorable v -> layout_unboxed_vector v
  | Punboxedoruntaggedint_ignorable i -> layout_unboxed_int i
  | Pproduct_ignorable kinds -> layout_of_ignorable_kinds kinds

let element_layout_of_array_kind = function
  | Pvaluearray cls -> layout_of_scannable_class cls
  | Pfloatarray -> layout_boxed_float Boxed_float64
  | Punboxedfloatarray bf -> layout_unboxed_float bf
  | Pgenarray -> layout_value_field
  | Punboxedoruntaggedintarray i -> layout_unboxed_int i
  | Punboxedvectorarray bv -> layout_unboxed_vector bv
  | Punboxedmaskarray -> layout_unboxed_mask
  | Pgcscannableproductarray kinds -> layout_of_scannable_kinds kinds
  | Pgcignorableproductarray kinds -> layout_of_ignorable_kinds kinds
  | Punspecializedarray ->
    Misc.fatal_error
      "Lambda.element_layout_of_array_kind: Punspecializedarray_ref"

let array_kind_of_array_ref_kind : array_ref_kind -> array_kind = function
  | Pgenarray_ref _ -> Pgenarray
  | Pvaluearray_ref cls -> Pvaluearray cls
  | Pfloatarray_ref _ -> Pfloatarray
  | Punboxedfloatarray_ref bf -> Punboxedfloatarray bf
  | Punboxedoruntaggedintarray_ref i -> Punboxedoruntaggedintarray i
  | Punboxedvectorarray_ref bv -> Punboxedvectorarray bv
  | Punboxedmaskarray_ref -> Punboxedmaskarray
  | Pgcscannableproductarray_ref kinds -> Pgcscannableproductarray kinds
  | Pgcignorableproductarray_ref kinds -> Pgcignorableproductarray kinds
  | Punspecializedarray_ref _ -> Punspecializedarray

let array_kind_of_array_set_kind : array_set_kind -> array_kind = function
  | Pgenarray_set _ -> Pgenarray
  | Pvaluearray_set (cls, _) -> Pvaluearray cls
  | Pfloatarray_set -> Pfloatarray
  | Punboxedfloatarray_set bf -> Punboxedfloatarray bf
  | Punboxedoruntaggedintarray_set i -> Punboxedoruntaggedintarray i
  | Punboxedvectorarray_set bv -> Punboxedvectorarray bv
  | Punboxedmaskarray_set -> Punboxedmaskarray
  | Pgcscannableproductarray_set (_, kinds) -> Pgcscannableproductarray kinds
  | Pgcignorableproductarray_set kinds -> Pgcignorableproductarray kinds
  | Punspecializedarray_set _ -> Punspecializedarray

let rec layout_of_mixed_block_element element =
  match element with
  | Value value_kind -> Pvalue value_kind
  | Float_boxed _ -> layout_boxed_float Boxed_float64
  | Float64 -> layout_unboxed_float Unboxed_float64
  | Float32 -> layout_unboxed_float Unboxed_float32
  | Bits8 -> layout_unboxed_int8
  | Bits16 -> layout_unboxed_int16
  | Bits32 -> layout_unboxed_int32
  | Bits64 -> layout_unboxed_int64
  | Word -> layout_unboxed_nativeint
  | Untagged_immediate -> layout_unboxed_int Untagged_int
  | Vec128 -> layout_unboxed_vector Unboxed_vec128
  | Vec256 -> layout_unboxed_vector Unboxed_vec256
  | Vec512 -> layout_unboxed_vector Unboxed_vec512
  | Mask -> layout_unboxed_mask
  | Void -> layout_void
  | Product shape ->
    Punboxed_product
      (Array.to_list (Array.map layout_of_mixed_block_element shape))
  | Splice_variable id -> Psplicevar id

let layout_of_mixed_block_shape
    : 'a. 'a mixed_block_element array -> path:int list -> layout
    = fun shape ~path ->
  layout_of_mixed_block_element (project_from_mixed_block_shape shape ~path)

let layout_of_module_field repr pos =
  match repr with
  | Module_value_only _ -> layout_value_field
  | Module_mixed (shape, _) ->
    layout_of_mixed_block_element shape.(pos)

let rec mixed_block_element_of_layout (layout : layout) :
    _ mixed_block_element =
  match layout with
  | Punboxed_product layouts ->
    Product (List.map mixed_block_element_of_layout layouts |> Array.of_list)
  | Ptop | Pbottom ->
    Misc.fatal_error "cannot convert top/bottom layout to mixed block element"
  | Pvalue value_kind -> Value value_kind
  | Punboxed_float Unboxed_float64 -> Float64
  | Punboxed_float Unboxed_float32 -> Float32
  | Punboxed_or_untagged_integer Unboxed_int64 -> Bits64
  | Punboxed_or_untagged_integer Unboxed_int32 -> Bits32
  | Punboxed_or_untagged_integer Untagged_int16 -> Bits16
  | Punboxed_or_untagged_integer Untagged_int8 -> Bits8
  | Punboxed_or_untagged_integer Unboxed_nativeint -> Word
  | Punboxed_vector Unboxed_vec128 -> Vec128
  | Punboxed_vector Unboxed_vec256 ->
    assert (not split_vectors);
    Vec256
  | Punboxed_vector Unboxed_vec512 ->
    assert (not split_vectors);
    Vec512
  | Punboxed_mask ->
    assert (not split_vectors);
    Mask
  | Punboxed_or_untagged_integer Untagged_int -> Untagged_immediate
  | Pvoid -> Void
  | Psplicevar id -> Splice_variable id

let scannable_class_of_externality ext =
  if Jkind_axis.Externality.(le ext (upper_bound_if_is_always_gc_ignorable ()))
  then gc_ignorable_or_null_class else any_value_class

let rec layout_of_mixed_block_element_for_idx_set
  ext (mbe : _ mixed_block_element)
  : layout =
  match mbe with
  | Product mbes ->
    (* Propagate known externality to components *)
    Punboxed_product
      (Array.to_list
        (Array.map (layout_of_mixed_block_element_for_idx_set ext) mbes))
  | Value value_kind ->
    Pvalue
      (Scannable.restrict value_kind
         (scannable_class_of_externality ext))
  | Float64 | Float_boxed _ -> Punboxed_float Unboxed_float64
  | Float32 -> Punboxed_float Unboxed_float32
  | Bits64 -> Punboxed_or_untagged_integer Unboxed_int64
  | Bits32 -> Punboxed_or_untagged_integer Unboxed_int32
  | Bits16 -> Punboxed_or_untagged_integer Untagged_int16
  | Bits8 -> Punboxed_or_untagged_integer Untagged_int8
  | Word -> Punboxed_or_untagged_integer Unboxed_nativeint
  | Vec128 -> layout_unboxed_vector Unboxed_vec128
  | Vec256 -> layout_unboxed_vector Unboxed_vec256
  | Vec512 -> layout_unboxed_vector Unboxed_vec512
  | Mask -> layout_unboxed_mask
  | Untagged_immediate -> Punboxed_or_untagged_integer Untagged_int
  | Void -> Pvoid
  | Splice_variable id -> Psplicevar id

let rec mixed_block_element_leaves (el : _ mixed_block_element)
  : _ mixed_block_element list =
  match el with
  | Void -> []
  | Product els ->
    List.concat_map mixed_block_element_leaves (Array.to_list els)
  | Value _ | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32
  | Bits64 | Word | Vec128 | Vec256 | Vec512 | Mask | Untagged_immediate
  | Splice_variable _ ->
    [el]

type will_be_reordered_acc = { seen_flat : bool; last_value_after_flat : bool }
let will_be_reordered (mbe : _ mixed_block_element) =
  let acc =
    List.fold_left
      (fun acc el ->
        match el with
        | Void | Product _ -> assert false
        | Splice_variable _ ->
          (* CR layout poly: Treat variables as potentially both, that causes
             this function to be maximally pessimistic. *)
          { seen_flat = true; last_value_after_flat = acc.seen_flat }
        | Value _ -> { acc with last_value_after_flat = acc.seen_flat }
        | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
        | Word | Vec128 |  Vec256 | Vec512 | Mask | Untagged_immediate ->
          { acc with seen_flat = true })
      { seen_flat = false; last_value_after_flat = false }
      (mixed_block_element_leaves mbe)
  in
  acc.last_value_after_flat

let primitive_result_layout (p : primitive) =
  assert (Clflags.target_is_native () || Clflags.is_flambda2 ());
  match p with
  | Pphys_equal (Eq | Noteq) -> layout_int
  | Pscalar op ->
    let result = Scalar.ignore_locality (Scalar.Operation.info op).result in
    (match result with
     | Value (Integral (Taggable (Int8 | Int16 | Int)))  -> layout_int
     | Value (Integral (Boxable (Int32 Any_locality_mode))) ->
       layout_boxed_int Boxed_int32
     | Value (Integral (Boxable (Int64 Any_locality_mode))) ->
       layout_boxed_int Boxed_int64
     | Value (Integral (Boxable (Nativeint Any_locality_mode))) ->
       layout_boxed_int Boxed_nativeint
     | Value (Floating (Float64 Any_locality_mode)) ->
       layout_boxed_float Boxed_float64
     | Value (Floating (Float32 Any_locality_mode)) ->
       layout_boxed_float Boxed_float32
     | Naked (Integral (Taggable Int8)) -> layout_unboxed_int8
     | Naked (Integral (Taggable Int16)) -> layout_unboxed_int16
     | Naked (Integral (Taggable Int)) -> layout_unboxed_int Untagged_int
     | Naked (Integral (Boxable (Int32 Any_locality_mode))) ->
       layout_unboxed_int32
     | Naked (Integral (Boxable (Int64 Any_locality_mode))) ->
       layout_unboxed_int64
     | Naked (Integral (Boxable (Nativeint Any_locality_mode))) ->
       layout_unboxed_nativeint
     | Naked (Floating (Float64 Any_locality_mode)) ->
       layout_unboxed_float Unboxed_float64
     | Naked (Floating (Float32 Any_locality_mode)) ->
       layout_unboxed_float Unboxed_float32)
  | Popaque layout | Pobj_magic layout -> layout
  | Pbytes_to_string | Pbytes_of_string -> layout_string
  | Pignore | Psetfield _ | Psetfield_computed _ | Psetfloatfield _ | Poffsetref _
  | Psetufloatfield _ | Psetmixedfield _
  | Pbytessetu | Pbytessets | Parraysetu _ | Parraysets _ | Pbigarrayset _
  | Pbytes_set_8 _
  | Pbytes_set_16 _ | Pbytes_set_32 _ | Pbytes_set_f32 _ | Pbytes_set_64 _
  | Pbytes_set_vec _ | Pbytes_set_mask _
  | Pbigstring_set_8 _ | Pbigstring_set_16 _ | Pbigstring_set_32 _
  | Pbigstring_set_f32 _ | Pbigstring_set_64 _ | Pbigstring_set_vec _
  | Pbigstring_set_mask _ | Pfloatarray_set_vec _ | Pint_array_set_vec _
  | Punboxed_float_array_set_vec _ | Punboxed_float32_array_set_vec _
  | Puntagged_int8_array_set_vec _ | Puntagged_int16_array_set_vec _
  | Punboxed_int32_array_set_vec _ | Punboxed_int64_array_set_vec _
  | Punboxed_nativeint_array_set_vec _
  | Parrayblit _
    -> layout_unit
  | Pgetglobal _ -> layout_module
    (* Note the assumption that predefs are always values *)
  | Pgetpredef _ -> layout_predef_value
  | Pmakeblock _ | Pmakefloatblock _ | Pmakearray _ | Pmakearray_dynamic _
  | Pduprecord _ | Pmakeufloatblock _ | Pmakelazyblock _
  | Pduparray _ | Pbigarraydim _ | Pobj_dup -> layout_block
  | Pfield _ | Pfield_computed _ -> layout_value_field
  | Punboxed_product_field (field, layouts) -> (Array.of_list layouts).(field)
  | Pmake_unboxed_product layouts -> layout_unboxed_product layouts
  | Parray_element_size_in_bytes _ -> layout_int
  | Pmake_idx_field _ | Pmake_idx_mixed_field _ | Pmake_idx_array _
  | Pidx_deepen _ ->
    Punboxed_or_untagged_integer Unboxed_int64
  | Pfloatfield _ -> layout_boxed_float Boxed_float64
  | Pufloatfield _ -> Punboxed_float Unboxed_float64
  | Pbox_vector (v, _) -> layout_boxed_vector v
  | Punbox_vector v -> layout_unboxed_vector (Primitive.unboxed_vector v)
  | Pbox_mask _ -> layout_boxed_mask
  | Punbox_mask -> layout_unboxed_mask
  | Pjoin_vec256 -> layout_unboxed_vector Unboxed_vec256
  | Psplit_vec256 ->
    Punboxed_product
      [Punboxed_vector Unboxed_vec128; Punboxed_vector Unboxed_vec128]
  | Pmixedfield (path, shape, _) -> layout_of_mixed_block_shape shape ~path
  | Pccall { prim_native_repr_res = _, repr_res } -> layout_of_extern_repr repr_res
  | Praise _ -> layout_bottom
  | Psequor | Psequand | Pnot
  | Pstringlength | Pstringrefu | Pstringrefs
  | Pbyteslength | Pbytesrefu | Pbytesrefs
  | Parraylength _ | Pisint _ | Pisnull | Pisout
  | Pstring_load_i8 { tagged = true; _ } | Pbytes_load_i8 { tagged = true; _ }
  | Pbigstring_load_i8 { tagged = true; _ }
  | Pstring_load_i16 { tagged = true; _ } | Pbytes_load_i16 { tagged = true; _ }
  | Pbigstring_load_i16 { tagged = true; _ }
  | Pstring_load_16 _ | Pbytes_load_16 _ | Pbigstring_load_16 _
  | Pprobe_is_enabled _
    -> layout_int
  | Pstring_load_i8 { tagged = false; _ } | Pbytes_load_i8 { tagged = false; _ }
  | Pbigstring_load_i8 { tagged = false; _ } ->
    layout_unboxed_int8
  | Pstring_load_i16 { tagged = false; _ }
  | Pbytes_load_i16 { tagged = false; _ }
  | Pbigstring_load_i16 { tagged = false; _ } ->
    layout_unboxed_int16
  | Parrayrefu (array_ref_kind, _, _) | Parrayrefs (array_ref_kind, _, _) ->
    element_layout_of_array_kind (array_kind_of_array_ref_kind array_ref_kind)
  | Punbox_unit -> layout_unboxed_unit
  | Pstring_load_32 { boxed = true; _ } | Pbytes_load_32 { boxed = true; _ }
  | Pbigstring_load_32 { boxed = true; _ } ->
    layout_boxed_int Boxed_int32
  | Pstring_load_f32 { boxed = true; _ } | Pbytes_load_f32 { boxed = true; _ }
  | Pbigstring_load_f32 { boxed = true; _ } ->
    layout_boxed_float Boxed_float32
  | Pstring_load_64 { boxed = true; _ } | Pbytes_load_64 { boxed = true; _ }
  | Pbigstring_load_64 { boxed = true; _ } ->
    layout_boxed_int Boxed_int64
  | Pstring_load_mask { boxed = true; _ }
  | Pbytes_load_mask { boxed = true; _ }
  | Pbigstring_load_mask { boxed = true; _ } -> layout_boxed_mask
  | Pstring_load_vec { size = Boxed_vec128; boxed = true; _ }
  | Pbytes_load_vec { size = Boxed_vec128; boxed = true; _ }
  | Pbigstring_load_vec { size = Boxed_vec128; boxed = true; _ } ->
    layout_boxed_vector Boxed_vec128
  | Pbigstring_load_32 { boxed = false; _ }
  | Pstring_load_32 { boxed = false; _ }
  | Pbytes_load_32 { boxed = false; _ } -> layout_unboxed_int Unboxed_int32
  | Pbigstring_load_f32 { boxed = false; _ }
  | Pstring_load_f32 { boxed = false; _ }
  | Pbytes_load_f32 { boxed = false; _ } -> layout_unboxed_float Unboxed_float32
  | Pbigstring_load_64 { boxed = false; _ }
  | Pstring_load_64 { boxed = false; _ }
  | Pbytes_load_64 { boxed = false; _ } -> layout_unboxed_int Unboxed_int64
  | Pstring_load_mask { boxed = false; _ }
  | Pbytes_load_mask { boxed = false; _ }
  | Pbigstring_load_mask { boxed = false; _ } -> layout_unboxed_mask
  | Pstring_load_vec { size = Boxed_vec128; boxed = false; _ }
  | Pbytes_load_vec { size = Boxed_vec128; boxed = false; _ }
  | Pbigstring_load_vec { size = Boxed_vec128; boxed = false; _ } ->
    layout_unboxed_vector Unboxed_vec128
  | Pstring_load_vec { size; boxed = false; _ }
  | Pbytes_load_vec { size; boxed = false; _ }
  | Pbigstring_load_vec { size; boxed = false; _ }
  | Pfloatarray_load_vec { size; boxed = false; _ }
  | Punboxed_float_array_load_vec { size; boxed = false; _ }
  | Punboxed_float32_array_load_vec { size; boxed = false; _ }
  | Pint_array_load_vec { size; boxed = false; _ }
  | Puntagged_int8_array_load_vec { size; boxed = false; _ }
  | Puntagged_int16_array_load_vec { size; boxed = false; _ }
  | Punboxed_int64_array_load_vec { size; boxed = false; _ }
  | Punboxed_nativeint_array_load_vec { size; boxed = false; _ }
  | Punboxed_int32_array_load_vec { size; boxed = false; _ } ->
    layout_unboxed_vector (unboxed_vector_of_boxed_vector size)
  | Pstring_load_vec { size; boxed = true; _ }
  | Pbytes_load_vec { size; boxed = true; _ }
  | Pbigstring_load_vec { size; boxed = true; _ }
  | Pfloatarray_load_vec { size; boxed = true; _ }
  | Punboxed_float_array_load_vec { size; boxed = true; _ }
  | Punboxed_float32_array_load_vec { size; boxed = true; _ }
  | Pint_array_load_vec { size; boxed = true; _ }
  | Puntagged_int8_array_load_vec { size; boxed = true; _ }
  | Puntagged_int16_array_load_vec { size; boxed = true; _ }
  | Punboxed_int64_array_load_vec { size; boxed = true; _ }
  | Punboxed_nativeint_array_load_vec { size; boxed = true; _ }
  | Punboxed_int32_array_load_vec { size; boxed = true; _ } ->
    layout_boxed_vector size
  | Pbigarrayref (_, _, kind, _) ->
    begin match kind with
    | Pbigarray_unknown -> layout_any_value
    | Pbigarray_float16 | Pbigarray_float32 ->
      (* float32 bigarrays return 64-bit floats for backward compatibility.
         Likewise for float16. *)
      layout_boxed_float Boxed_float64
    | Pbigarray_float32_t -> layout_boxed_float Boxed_float32
    | Pbigarray_float64 -> layout_boxed_float Boxed_float64
    | Pbigarray_sint8 | Pbigarray_uint8
    | Pbigarray_sint16 | Pbigarray_uint16
    | Pbigarray_caml_int -> layout_int
    | Pbigarray_int32 -> layout_boxed_int Boxed_int32
    | Pbigarray_int64 -> layout_boxed_int Boxed_int64
    | Pbigarray_native_int -> layout_boxed_int Boxed_nativeint
    | Pbigarray_complex32 | Pbigarray_complex64 ->
      layout_block
    end
  | Pctconst Standard_library_default -> layout_string
  | Pctconst (
    Big_endian | Word_size | Int_size | Max_wosize
    | Ostype_unix | Ostype_cygwin | Ostype_win32 | Backend_type
    | Arch_amd64 | Arch_arm64
  ) ->
    (* Compile-time constants only ever return ints for now,
       enumerate them all to be sure to modify this if it becomes wrong. *)
    layout_int
  | Pint_as_pointer _ ->
    (* CR ncourant: use an unboxed int64 here when it exists *)
    layout_any_value
  | (Parray_to_iarray | Parray_of_iarray) -> layout_any_value
  | Pget_header _ -> layout_boxed_int Boxed_nativeint
  | Pwith_stack | Pwith_stack_preemptible
  | Pcontinue | Pdiscontinue | Pdiscontinue_with_backtrace
  | Pperform | Preperform ->
    layout_any_value
  | Patomic_load_field { immediate_or_pointer } ->
    layout_of_scannable_class
      (scannable_class_of_immediate_or_pointer immediate_or_pointer)
  | Patomic_load_mixed_field { index ; shape } ->
    layout_of_mixed_block_shape shape ~path:[index]
  | Patomic_set_field _ | Patomic_set_mixed_field _ -> layout_unit
  | Patomic_exchange_field { immediate_or_pointer; _ }
  | Patomic_compare_exchange_field { immediate_or_pointer; _ } ->
    layout_of_scannable_class
      (scannable_class_of_immediate_or_pointer immediate_or_pointer)
  | Patomic_compare_set_field _
  | Patomic_fetch_add_field -> layout_int
  | Patomic_load_idx { layout } -> layout
  | Patomic_set_idx _ -> layout_unit
  | Patomic_exchange_idx { layout; _ } -> layout
  | Patomic_compare_exchange_idx { layout; _ } -> layout
  | Patomic_compare_set_idx _
  | Patomic_fetch_add_idx -> layout_int
  | Pdls_get | Ptls_get -> layout_any_value
  | Pdomain_index -> layout_unboxed_int Untagged_int
  | Pthread_self_id -> layout_int
  | Patomic_add_field
  | Patomic_sub_field
  | Patomic_land_field
  | Patomic_lor_field
  | Patomic_lxor_field
  | Patomic_add_idx
  | Patomic_sub_idx
  | Patomic_land_idx
  | Patomic_lor_idx
  | Patomic_lxor_idx
  | Ppoll -> layout_unit
  | Pcpu_relax -> layout_unit
  | Preinterpret_tagged_int63_as_unboxed_int64 -> layout_unboxed_int64
  | Preinterpret_unboxed_int64_as_tagged_int63 -> layout_int
  | Preinterpret_boxed_vector_as_tuple v -> layout_tupled_vector v
  | Preinterpret_tuple_as_boxed_vector v -> layout_boxed_vector v
  | Preinterpret_boxed_mask_as_tuple -> layout_tupled_mask
  | Preinterpret_tuple_as_boxed_mask -> layout_boxed_mask
  | Ppeek layout -> (
      match layout with
      | Ppp_tagged_immediate -> layout_int_or_null
      | Ppp_untagged_immediate -> layout_unboxed_int Untagged_int
      | Ppp_unboxed_float32 -> layout_unboxed_float Unboxed_float32
      | Ppp_unboxed_float -> layout_unboxed_float Unboxed_float64
      | Ppp_untagged_int8 -> layout_unboxed_int8
      | Ppp_untagged_int16 -> layout_unboxed_int16
      | Ppp_unboxed_int32 -> layout_unboxed_int32
      | Ppp_unboxed_int64 -> layout_unboxed_int64
      | Ppp_unboxed_nativeint -> layout_unboxed_nativeint
    )
  | Ppoke _ -> layout_unit
  | Pget_idx (layout, _) -> layout
  | Pset_idx _ -> layout_unit
  | Pget_ptr (layout, _) -> layout
  | Pset_ptr _ -> layout_unit
  | Pget_ext_ptr (layout, _) -> layout
  | Pset_ext_ptr _ -> layout_unit
  | Pbox (_layout, _) ->
    (* CR box: Once we box some things as tagged immediates, we should compute
       a more precise layout here. For instance, a [bits8 box] could get
       [layout_int]. If we add mutability tracking (depending on when
       specialization happens), we could compute more precise layouts too,
       like that of a tuple. *)
    layout_block
  | Punbox layout -> layout

let array_ref_kind mode = function
  | Pgenarray -> Pgenarray_ref mode
  | Pvaluearray cls -> Pvaluearray_ref cls
  | Pfloatarray -> Pfloatarray_ref mode
  | Punboxedoruntaggedintarray int_kind ->
    Punboxedoruntaggedintarray_ref int_kind
  | Punboxedfloatarray float_kind -> Punboxedfloatarray_ref float_kind
  | Punboxedvectorarray vec_kind -> Punboxedvectorarray_ref vec_kind
  | Punboxedmaskarray -> Punboxedmaskarray_ref
  | Pgcscannableproductarray kinds -> Pgcscannableproductarray_ref kinds
  | Pgcignorableproductarray kinds -> Pgcignorableproductarray_ref kinds
  | Punspecializedarray -> Punspecializedarray_ref mode

let array_set_kind mode = function
  | Pgenarray -> Pgenarray_set mode
  | Pvaluearray cls -> Pvaluearray_set (cls, mode)
  | Pfloatarray -> Pfloatarray_set
  | Punboxedoruntaggedintarray int_kind ->
    Punboxedoruntaggedintarray_set int_kind
  | Punboxedfloatarray float_kind -> Punboxedfloatarray_set float_kind
  | Punboxedvectorarray vec_kind -> Punboxedvectorarray_set vec_kind
  | Punboxedmaskarray -> Punboxedmaskarray_set
  | Pgcscannableproductarray kinds -> Pgcscannableproductarray_set (mode, kinds)
  | Pgcignorableproductarray kinds -> Pgcignorableproductarray_set kinds
  | Punspecializedarray -> Punspecializedarray_set mode

let array_ref_kind_of_array_set_kind (kind : array_set_kind) mode
      : array_ref_kind =
  match kind with
  | Pvaluearray_set (cls, _) -> Pvaluearray_ref cls
  | Punboxedfloatarray_set uf -> Punboxedfloatarray_ref uf
  | Punboxedoruntaggedintarray_set ui -> Punboxedoruntaggedintarray_ref ui
  | Punboxedvectorarray_set uv -> Punboxedvectorarray_ref uv
  | Punboxedmaskarray_set -> Punboxedmaskarray_ref
  | Pgcscannableproductarray_set (_, scannables) ->
    Pgcscannableproductarray_ref scannables
  | Pgcignorableproductarray_set ignorables ->
    Pgcignorableproductarray_ref ignorables
  | Pgenarray_set _ -> Pgenarray_ref mode
  | Pfloatarray_set -> Pfloatarray_ref mode
  | Punspecializedarray_set _ -> Punspecializedarray_ref mode

let may_allocate_in_region lam =
  (* loop_region raises, if the lambda might allocate in parent region *)
  let rec loop_region lam =
    shallow_iter ~tail:(function
      | Lexclave body -> loop body
      | lam -> loop_region lam
    ) ~non_tail:(fun lam -> loop_region lam) lam
  and loop = function
    | Lvar _ | Lmutvar _ | Lconst _ -> ()

    | Lfunction {mode=Alloc_heap} | Lkindtemplate {ktmpl_body={mode=Alloc_heap}}
    | Ltemplate {mode=Alloc_heap} -> ()
    | Lfunction {mode=Alloc_local}
    | Lkindtemplate {ktmpl_body={mode=Alloc_local}}
    | Ltemplate {mode=Alloc_local} -> raise Exit

    | Lapply {ap_mode=Maybe_alloc_stack}
    | Lkindinstantiate {kinst_mode=Maybe_alloc_stack}
    | Linstantiate {ap_mode=Maybe_alloc_stack}
    | Lsend (_,_,_,_,_,Maybe_alloc_stack,_,_,_) -> raise Exit

    | Lprim (prim, args, _) ->
       begin match primitive_may_allocate prim with
       | Some Alloc_local -> raise Exit
       | None | Some Alloc_heap ->
          List.iter loop args
       end
    | Lregion (body, _layout) ->
       (* [body] might allocate in the parent region because of exclave, and thus
          [Lregion body] might allocate in the current region *)
      loop_region body
    | Lexclave _body ->
      (* [_body] might do local allocations, but not in the current region;
        rather, it's in the parent region *)
      ()
    | Lwhile {wh_cond; wh_body} -> loop wh_cond; loop wh_body
    | Lfor {for_from; for_to; for_body} -> loop for_from; loop for_to; loop for_body
    | ( Lapply _  | Lkindinstantiate _ | Linstantiate _ | Llet _ | Lmutlet _
      | Lletrec _ | Lswitch _ | Lstringswitch _ | Lstaticraise _
      | Lstaticcatch _ | Ltrywith _ | Lifthenelse _ | Lsequence _ | Lassign _
      | Lsend _ | Levent _ | Lifused _) as lam ->
       iter_head_constructor loop lam
  in
  if not Config.stack_allocation then false
  else begin
    match loop lam with
    | () -> false
    | exception Exit -> true
  end

let simple_prim_on_values ~name ~arity ~alloc =
  Primitive.make
    ~name
    ~alloc
    ~c_builtin:false
    ~effects:Arbitrary_effects
    ~coeffects:Has_coeffects
    ~native_name:""
    ~native_repr_args:
      (Primitive.make_prim_repr_args arity
        (Primitive.Prim_global,Same_as_ocaml_repr Jkind.Sort.Const.scannable))
    ~native_repr_res:
      (Prim_global, Same_as_ocaml_repr Jkind.Sort.Const.scannable)
    ~is_layout_poly:false

(* The "count_initializers_*" functions count the number of individual
   components in an initializer for the corresponding array kind _after_
   unarization.  These are used to implement the "%array_element_size_in_bytes"
   primitives for products, as each such component takes a full word in product
   arrays. *)
let rec count_initializers_scannable
      (scannable : scannable_product_element_kind) =
  match scannable with
  | Pvalue_scannable _ -> 1
  | Pproduct_scannable scannables ->
    List.fold_left
      (fun acc scannable -> acc + count_initializers_scannable scannable)
      0 scannables

let rec count_initializers_ignorable
    (ignorable : ignorable_product_element_kind) =
  match ignorable with
  | Pvalue_ignorable _
  | Punboxedfloat_ignorable _
  | Punboxedoruntaggedint_ignorable _ -> 1
  | Punboxedvector_ignorable Unboxed_vec128 -> 2
  | Punboxedvector_ignorable Unboxed_vec256 -> 4
  | Punboxedvector_ignorable Unboxed_vec512 -> 8
  | Pproduct_ignorable ignorables ->
    List.fold_left
      (fun acc ignorable -> acc + count_initializers_ignorable ignorable)
      0 ignorables

let count_initializers_array_kind (lambda_array_kind : array_kind) =
  match lambda_array_kind with
  | Pgenarray | Pvaluearray _ | Pfloatarray
  | Punboxedfloatarray _
  | Punboxedoruntaggedintarray _
  | Punboxedmaskarray -> 1
  | Punboxedvectorarray Unboxed_vec128 -> 2
  | Punboxedvectorarray Unboxed_vec256 -> 4
  | Punboxedvectorarray Unboxed_vec512 -> 8
  | Pgcscannableproductarray scannables ->
    List.fold_left
      (fun acc scannable -> acc + count_initializers_scannable scannable)
      0 scannables
  | Pgcignorableproductarray ignorables ->
    List.fold_left
      (fun acc ignorable -> acc + count_initializers_ignorable ignorable)
      0 ignorables
  | Punspecializedarray ->
    Misc.fatal_error
      "Lambda.count_initializers_array_kind: Punspecializedarray"

let array_element_size_in_bytes (array_kind : array_kind) =
  if Clflags.target_is_jsir () then
    (* JSIR arrays have one slot per unarised element, and block index
       arithmetic counts every slot as 8 bytes. In particular, arrays of small
       scalars are not packed. *)
    8 * count_initializers_array_kind array_kind
  else
  match array_kind with
  | Pgenarray | Pvaluearray _ | Pfloatarray -> 8
  | Punboxedfloatarray Unboxed_float32 ->
    (* float32_u arrays are packed *)
    4
  | Punboxedfloatarray Unboxed_float64 -> 8
  | Punboxedoruntaggedintarray Untagged_int8 ->
    (* int8# arrays are packed *)
    1
  | Punboxedoruntaggedintarray Untagged_int16 ->
    (* int16# arrays are packed *)
    2
  | Punboxedoruntaggedintarray Unboxed_int32 ->
    (* int32_u arrays are packed *)
    4
  | Punboxedoruntaggedintarray
      (Untagged_int | Unboxed_int64 | Unboxed_nativeint) ->
    8
  | Punboxedvectorarray Unboxed_vec128 -> 16
  | Punboxedvectorarray Unboxed_vec256 -> 32
  | Punboxedvectorarray Unboxed_vec512 -> 64
  | Punboxedmaskarray -> 8
  | Pgcscannableproductarray _ | Pgcignorableproductarray _ ->
    (* All elements of unboxed product arrays are currently 8 bytes wide. *)
    count_initializers_array_kind array_kind * 8
  | Punspecializedarray ->
    Misc.fatal_error
      "Lambda.array_element_size_in_bytes: Punspecializedarray"

let rec ignorable_product_element_kind_involves_value
    (kind : ignorable_product_element_kind) =
  match kind with
  | Pvalue_ignorable _ -> true
  | Punboxedfloat_ignorable _
  | Punboxedvector_ignorable _
  | Punboxedoruntaggedint_ignorable _ -> false
  | Pproduct_ignorable kinds ->
    List.exists ignorable_product_element_kind_involves_value kinds

(* Construction helpers *)

let unary p arg ~loc = Lprim (Pscalar (Unary p), [arg], loc)
let binary p x y ~loc = Lprim (Pscalar (Binary p), [x; y], loc)

let mk_integral_binop op =
  fun size x y ~loc -> binary (Integral (size, op)) x y ~loc

let mk_integral_unop op =
  fun size x ~loc -> unary (Integral (size, op)) x ~loc

let succ = mk_integral_unop Succ
let pred = mk_integral_unop Pred
let add = mk_integral_binop Add
let sub = mk_integral_binop Sub
let and_ = mk_integral_binop And
let icmp cmp size x y ~loc = binary (Icmp (size, cmp)) x y ~loc
let phys_equal x y ~loc = Lprim (Pphys_equal Eq, [x;y], loc)

let static_cast ~src ~dst arg ~loc = unary (Static_cast {src; dst}) arg ~loc

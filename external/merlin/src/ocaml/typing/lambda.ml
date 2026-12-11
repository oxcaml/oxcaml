(* The lambda representation is of no interest for Merlin, but some types are
   used by [value_rec_check]. *)

type immediate_or_pointer =
  | Immediate
  | Gc_ignorable
  | Pointer

type boxed_float = Primitive.boxed_float =
  | Boxed_float64
  | Boxed_float32

type boxed_integer = Primitive.boxed_integer =
  | Boxed_int64
  | Boxed_nativeint
  | Boxed_int32

type boxed_vector = Primitive.boxed_vector =
  | Boxed_vec128
  | Boxed_vec256
  | Boxed_vec512

type unboxed_float = Primitive.unboxed_float =
  | Unboxed_float64
  | Unboxed_float32

type unboxed_or_untagged_integer = Primitive.unboxed_or_untagged_integer =
  | Unboxed_int64
  | Unboxed_nativeint
  | Unboxed_int32
  | Untagged_int16
  | Untagged_int8
  | Untagged_int

type unboxed_vector = Primitive.unboxed_vector =
  | Unboxed_vec128
  | Unboxed_vec256
  | Unboxed_vec512

module Gc_ignorable_class = struct
  type t = Scannable.Class.t

  let create cls = cls
end

type scannable_product_element_kind =
  | Pvalue_scannable of Scannable.Class.t
  | Pproduct_scannable of scannable_product_element_kind list

type ignorable_product_element_kind =
  | Pvalue_ignorable of Gc_ignorable_class.t
  | Punboxedfloat_ignorable of unboxed_float
  | Punboxedvector_ignorable of unboxed_vector
  | Punboxedoruntaggedint_ignorable of unboxed_or_untagged_integer
  | Pproduct_ignorable of ignorable_product_element_kind list

type array_kind =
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

type nullable =
  | Nullable
  | Non_nullable

let any_value_class =
  Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:true
    ~may_be_ooh_block:true ~may_be_heap_block:true

let split_vectors =
  (* The compiler toggles this value based on the target architecture. Since we don't have
     a target architecture, we arbitrarily choose the x86 case. *)
  false

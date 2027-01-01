(* The lambda representation is of no interest for Merlin, but some types are
   used by [value_rec_check]. *)

type immediate_or_pointer =
  | Immediate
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

type scannable_product_element_kind =
  | Pint_scannable
  | Paddr_scannable
  | Pproduct_scannable of scannable_product_element_kind list

type ignorable_product_element_kind =
  | Pint_ignorable
  | Punboxedfloat_ignorable of unboxed_float
  | Punboxedvector_ignorable of unboxed_vector
  | Punboxedoruntaggedint_ignorable of unboxed_or_untagged_integer
  | Pproduct_ignorable of ignorable_product_element_kind list

type array_kind =
    Pgenarray | Paddrarray | Pgcignorableaddrarray | Pintarray | Pfloatarray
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

let split_vectors =
  (* The compiler toggles this value based on the target architecture. Since we don't have
     a target architecture, we arbitrarily choose the x86 case. *)
  false

type boxing_classification =
  | Block
  | Tagged of unboxed_or_untagged_integer
  | Tagged_int32_if_fits
  | Tagged_float32_if_fits
  | Boxed_float
  | Void_immediate

(* The compiler defines [classify_record_boxing] by translating the shape to a
   [layout]. Merlin has no [layout] type, so this works on the shape directly.
   This has to be kept in sync with the rest of the compiler, but it seems hard
   to avoid doing so. *)
let rec is_addressable_element : Types.mixed_block_element -> bool = function
  | Scannable _ | Bits64 | Word | Vec128 | Vec256 | Vec512 | Mask
  | Addressable _ ->
    true
  | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Untagged_immediate | Void ->
    false
  | Product shape -> Array.for_all is_addressable_element shape

let rec classify_element_boxing : Types.mixed_block_element -> _ = function
  | Void -> Void_immediate
  | Untagged_immediate -> Tagged Untagged_int
  | Bits8 -> Tagged Untagged_int8
  | Bits16 -> Tagged Untagged_int16
  | Bits32 -> Tagged_int32_if_fits
  | Float32 -> Tagged_float32_if_fits
  | Float64 -> Boxed_float
  | Scannable _ | Bits64 | Word | Vec128 | Vec256 | Vec512 | Mask
  | Addressable _ ->
    Block
  | Product shape -> classify_product_boxing shape

and classify_product_boxing shape =
  let rec non_void_leaves_if_no_addressable acc
      (elt : Types.mixed_block_element) =
    match acc, elt with
    | None, _ -> None
    | Some _, Void -> acc
    | Some _, Product elts ->
      Array.fold_left non_void_leaves_if_no_addressable acc elts
    | Some leaves, _ ->
      if is_addressable_element elt then None else Some (elt :: leaves)
  in
  match Array.fold_left non_void_leaves_if_no_addressable (Some []) shape with
  | Some [] -> Void_immediate
  | Some [Float64] -> Block
  | Some [leaf] -> classify_element_boxing leaf
  | None | Some (_ :: _ :: _) -> Block

let classify_record_boxing (shape : Types.mixed_product_shape) =
  match shape with
  | [| elt |] -> classify_element_boxing elt
  | _ -> classify_product_boxing shape

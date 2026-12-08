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

[@@@ocaml.warning "+a-40-41-42"]

open! Int_replace_polymorphic_compare [@@warning "-66"]

type int_width =
  | Int64
  | Int63
  | Int32
  | Int16
  | Int8

let bits_of_int_width = function
  | Int64 -> 64
  | Int63 -> 63
  | Int32 -> 32
  | Int16 -> 16
  | Int8 -> 8

let equal_int_width x y =
  match x, y with
  | Int64, Int64 | Int63, Int63 | Int32, Int32 | Int16, Int16 | Int8, Int8 ->
    true
  | (Int64 | Int63 | Int32 | Int16 | Int8), _ -> false

let string_of_int_width = function
  | Int64 -> "int64"
  | Int63 -> "int63"
  | Int32 -> "int32"
  | Int16 -> "int16"
  | Int8 -> "int8"

type machtype_component = Cmx_format.machtype_component =
  | Val
  | Addr
  | Tagged_int
  | Naked_int
  | Static_block
  | Code_pointer
  | Out_of_heap_data_pointer
  | Float
  | Vec128
  | Vec256
  | Vec512
  | Mask
  | Float32
  | Valx2

type machtype = machtype_component array

(* Note: To_cmm_expr.translate_apply0 relies on non-void [machtype_component]s
   being singleton arrays. *)
(* CR mshinwell/xclerc: Maybe this should be a variant type instead, or an
   option. *)
let typ_void = ([||] : machtype_component array)

let typ_val = [| Val |]

let typ_addr = [| Addr |]

let typ_tagged_int = [| Tagged_int |]

let typ_naked_int = [| Naked_int |]

let typ_static_block = [| Static_block |]

let typ_code_pointer = [| Code_pointer |]

let typ_out_of_heap_data_pointer = [| Out_of_heap_data_pointer |]

let typ_float = [| Float |]

let typ_float32 = [| Float32 |]

let typ_vec128 = [| Vec128 |]

let typ_vec256 = [| Vec256 |]

let typ_vec512 = [| Vec512 |]

let typ_mask = [| Mask |]

let typ_int128 = [| Naked_int; Naked_int |]

let encode_tagged_int n = Nativeint.(logor (shift_left (of_int n) 1) 1n)

let string_of_machtype_component (comp : machtype_component) =
  match comp with
  | Val -> "Val"
  | Addr -> "Addr"
  | Tagged_int -> "Tagged_int"
  | Naked_int -> "Naked_int"
  | Static_block -> "Static_block"
  | Code_pointer -> "Code_pointer"
  | Out_of_heap_data_pointer -> "Out_of_heap_data_pointer"
  | Float -> "Float"
  | Vec128 -> "Vec128"
  | Vec256 -> "Vec256"
  | Vec512 -> "Vec512"
  | Mask -> "Mask"
  | Float32 -> "Float32"
  | Valx2 -> "Valx2"

(** [machtype_component]s are partially ordered as follows:

    {v
              Addr
              ^  ^
             /    \
           Val   Out_of_heap_data_pointer
           ^ ^
          /   \
    Tagged_int   Static_block
    v}
    (all of the [machtype_component]s not in the diagram are unordered relative
    to every other [machtype_component].)

    In particular, [Addr] must be above [Val], to ensure that if there is a join
    point between a code path yielding [Addr] and one yielding [Val] then the
    result is treated as a derived pointer into the heap (i.e. [Addr]). (Such a
    result may not be live across any call site or a fatal compiler error will
    result.) [Out_of_heap_data_pointer] is below [Addr] so it can be used for
    pointer arithmetic and loads/stores. The order is used only in selection,
    Valx2 is generated after selection. *)

exception Incomparable_components

let lub_component_result comp1 comp2 =
  match comp1, comp2 with
  | Naked_int, Naked_int -> Naked_int
  | Tagged_int, Tagged_int -> Tagged_int
  | Static_block, Static_block -> Static_block
  | Static_block, (Tagged_int | Val) | (Tagged_int | Val), Static_block -> Val
  | Static_block, Addr | Addr, Static_block -> Addr
  | Tagged_int, Val -> Val
  | Tagged_int, Addr -> Addr
  | Val, Tagged_int -> Val
  | Val, Val -> Val
  | Val, Addr -> Addr
  | Addr, Tagged_int -> Addr
  | Addr, Addr -> Addr
  | Addr, Val -> Addr
  | Out_of_heap_data_pointer, Out_of_heap_data_pointer ->
    Out_of_heap_data_pointer
  | Out_of_heap_data_pointer, (Tagged_int | Addr | Val | Static_block)
  | (Tagged_int | Addr | Val | Static_block), Out_of_heap_data_pointer ->
    Addr
  | Code_pointer, Code_pointer -> Code_pointer
  | Float, Float -> Float
  | Float32, Float32 -> Float32
  | Vec128, Vec128 -> Vec128
  | Vec256, Vec256 -> Vec256
  | Vec512, Vec512 -> Vec512
  | Mask, Mask -> Mask
  | Naked_int, (Tagged_int | Addr | Val | Static_block)
  | (Tagged_int | Addr | Val | Static_block), Naked_int
  | ( (Tagged_int | Naked_int | Addr | Val | Static_block),
      (Float | Float32 | Vec128 | Vec256 | Vec512 | Mask) )
  | ( (Float | Float32 | Vec128 | Vec256 | Vec512 | Mask),
      (Tagged_int | Naked_int | Addr | Val | Static_block) )
  | Code_pointer, Out_of_heap_data_pointer
  | Out_of_heap_data_pointer, Code_pointer
  | ( (Code_pointer | Out_of_heap_data_pointer),
      ( Tagged_int | Naked_int | Addr | Val | Static_block | Float | Float32
      | Vec128 | Vec256 | Vec512 | Mask ) )
  | ( ( Tagged_int | Naked_int | Addr | Val | Static_block | Float | Float32
      | Vec128 | Vec256 | Vec512 | Mask ),
      (Code_pointer | Out_of_heap_data_pointer) )
  | (Float | Float32 | Vec256 | Vec512 | Mask), (Vec128 | Vec256 | Vec512)
  | (Vec128 | Vec256 | Vec512), (Float | Float32 | Vec256 | Vec512 | Mask)
  | Mask, (Float | Float32)
  | (Float | Float32), Mask
  | Float32, Float
  | Float, Float32 ->
    raise Incomparable_components
  | Valx2, _ | _, Valx2 ->
    Misc.fatal_errorf "Unexpected machtype_component Valx2"

let lub_component comp1 comp2 =
  try lub_component_result comp1 comp2
  with Incomparable_components ->
    (* Float unboxing code must be sure to avoid this case. *)
    Misc.fatal_errorf
      "Cmm.lub_component: unexpected machtype_component combination (%s, %s)"
      (string_of_machtype_component comp1)
      (string_of_machtype_component comp2)

let lub_component_opt comp1 comp2 =
  try Some (lub_component_result comp1 comp2)
  with Incomparable_components -> None

let ge_component_result comp1 comp2 =
  match comp1, comp2 with
  | Naked_int, Naked_int -> true
  | Tagged_int, Tagged_int -> true
  | Static_block, Static_block -> true
  | (Val | Addr), Static_block -> true
  | Static_block, (Tagged_int | Val | Addr) | Tagged_int, Static_block -> false
  | Tagged_int, Addr -> false
  | Tagged_int, Val -> false
  | Val, Tagged_int -> true
  | Val, Val -> true
  | Val, Addr -> false
  | Addr, Tagged_int -> true
  | Addr, Addr -> true
  | Addr, Val -> true
  | Addr, Out_of_heap_data_pointer -> true
  | Out_of_heap_data_pointer, Out_of_heap_data_pointer -> true
  | Code_pointer, Code_pointer -> true
  | Float, Float -> true
  | Float32, Float32 -> true
  | Vec128, Vec128 -> true
  | Vec256, Vec256 -> true
  | Vec512, Vec512 -> true
  | Mask, Mask -> true
  | Code_pointer, Out_of_heap_data_pointer
  | Out_of_heap_data_pointer, Code_pointer
  | ( (Code_pointer | Out_of_heap_data_pointer),
      ( Tagged_int | Naked_int | Val | Addr | Static_block | Float | Float32
      | Vec128 | Vec256 | Vec512 | Mask ) )
  | ( ( Tagged_int | Naked_int | Val | Addr | Static_block | Float | Float32
      | Vec128 | Vec256 | Vec512 | Mask ),
      (Code_pointer | Out_of_heap_data_pointer) ) ->
    false
  | Naked_int, (Tagged_int | Addr | Val | Static_block)
  | (Tagged_int | Addr | Val | Static_block), Naked_int
  | ( (Tagged_int | Naked_int | Addr | Val | Static_block),
      (Float | Float32 | Vec128 | Vec256 | Vec512 | Mask) )
  | ( (Float | Float32 | Vec128 | Vec256 | Vec512 | Mask),
      (Tagged_int | Naked_int | Addr | Val | Static_block) )
  | (Float | Float32 | Vec256 | Vec512 | Mask), (Vec128 | Vec256 | Vec512)
  | (Vec128 | Vec256 | Vec512), (Float | Float32 | Vec256 | Vec512 | Mask)
  | Mask, (Float | Float32)
  | (Float | Float32), Mask
  | Float32, Float
  | Float, Float32 ->
    raise Incomparable_components
  | Valx2, _ | _, Valx2 ->
    Misc.fatal_error "Unexpected machtype_component Valx2"

let ge_component comp1 comp2 =
  try ge_component_result comp1 comp2
  with Incomparable_components ->
    Misc.fatal_errorf
      "Cmm.ge_component: unexpected machtype_component combination (%s, %s)"
      (string_of_machtype_component comp1)
      (string_of_machtype_component comp2)

let ge_component_bool comp1 comp2 =
  try ge_component_result comp1 comp2 with Incomparable_components -> false

type exttype =
  | XInt
  | XInt8
  | XInt16
  | XInt32
  | XInt64
  | XMask
  | XFloat32
  | XFloat
  | XVec128
  | XVec256
  | XVec512
  | XDummy_int
  | XDummy_float
  | XFat_pointer

let is_dummy_exttype = function
  | XDummy_int | XDummy_float -> true
  | XInt | XInt8 | XInt16 | XInt32 | XInt64 | XMask | XFloat32 | XFloat
  | XVec128 | XVec256 | XVec512 | XFat_pointer ->
    false

let machtype_of_exttype = function
  | XInt ->
    (* [XInt] only gets created from values, and LLVM needs to keep track of
       them properly. *)
    typ_val
  | XInt8 -> typ_naked_int
  | XInt16 -> typ_naked_int
  | XInt32 -> typ_naked_int
  | XInt64 -> typ_naked_int
  | XMask -> typ_mask
  | XFloat -> typ_float
  | XFloat32 -> typ_float32
  | XVec128 -> typ_vec128
  | XVec256 -> typ_vec256
  | XVec512 -> typ_vec512
  | XDummy_int -> typ_naked_int
  | XDummy_float -> typ_float
  | XFat_pointer -> Array.append typ_val typ_naked_int

let machtype_of_exttype_list xtl =
  Array.concat (List.map machtype_of_exttype xtl)

type stack_align =
  | Align_16
  | Align_32
  | Align_64

let equal_stack_align left right =
  match left, right with
  | Align_16, Align_16 | Align_32, Align_32 | Align_64, Align_64 -> true
  | (Align_16 | Align_32 | Align_64), _ -> false

type integer_comparison = Scalar.Integer_comparison.t =
  | Ceq
  | Cne
  | Clt
  | Cgt
  | Cle
  | Cge
  | Cult
  | Cugt
  | Cule
  | Cuge

let negate_integer_comparison = Scalar.Integer_comparison.negate

let swap_integer_comparison = Scalar.Integer_comparison.swap

(* With floats [not (x < y)] is not the same as [x >= y] due to NaNs, so we
   provide additional comparisons to represent the negations.*)
type float_comparison = Scalar.Float_comparison.t =
  | CFeq
  | CFneq
  | CFlt
  | CFnlt
  | CFgt
  | CFngt
  | CFle
  | CFnle
  | CFge
  | CFnge

let negate_float_comparison = Scalar.Float_comparison.negate

let swap_float_comparison = Scalar.Float_comparison.swap

type label = Label.t

let new_label = Label.new_label

let set_label = Label.set_label

let cur_label = Label.cur_label

type static_label = Lambda.static_label

type exit_label =
  | Return_lbl
  | Lbl of static_label

type prefetch_temporal_locality_hint =
  | Nonlocal
  | Low
  | Moderate
  | High

type atomic_op =
  | Fetch_and_add
  | Add
  | Sub
  | Land
  | Lor
  | Lxor
  | Exchange
  | Compare_set
  | Compare_exchange

let equal_atomic_op left right =
  match left, right with
  | Fetch_and_add, Fetch_and_add
  | Add, Add
  | Sub, Sub
  | Land, Land
  | Lor, Lor
  | Lxor, Lxor
  | Exchange, Exchange
  | Compare_set, Compare_set
  | Compare_exchange, Compare_exchange ->
    true
  | ( ( Fetch_and_add | Add | Sub | Land | Lor | Lxor | Exchange | Compare_set
      | Compare_exchange ),
      _ ) ->
    false

type atomic_bitwidth =
  | Thirtytwo
  | Sixtyfour
  | Word

let equal_atomic_bitwidth (left : atomic_bitwidth) (right : atomic_bitwidth) =
  match left, right with
  | Thirtytwo, Thirtytwo -> true
  | Sixtyfour, Sixtyfour -> true
  | Word, Word -> true
  | (Thirtytwo | Sixtyfour | Word), _ -> false

type effects =
  | No_effects
  | Arbitrary_effects

let equal_effects left right =
  match left, right with
  | No_effects, No_effects | Arbitrary_effects, Arbitrary_effects -> true
  | (No_effects | Arbitrary_effects), _ -> false

type coeffects =
  | No_coeffects
  | Has_coeffects

type is_global =
  | Global
  | Local

let equal_is_global g g' =
  match g, g' with
  | Local, Local | Global, Global -> true
  | Local, Global | Global, Local -> false

type symbol =
  { sym_name : string;
    sym_global : is_global;
    sym_type : machtype
  }

type phantom_defining_expr =
  | Cphantom_const_int of Targetint.t
  | Cphantom_const_symbol of symbol
  | Cphantom_var of Backend_var.t
  | Cphantom_offset_var of
      { var : Backend_var.t;
        offset_in_words : int
      }
  | Cphantom_read_field of
      { var : Backend_var.t;
        field : int
      }
  | Cphantom_read_symbol_field of
      { sym : symbol;
        field : int
      }
  | Cphantom_block of
      { tag : int;
        fields : Backend_var.t list
      }

type trywith_shared_label = Lambda.static_label

type trap_action =
  | Push of trywith_shared_label
  | Pop of trywith_shared_label

type bswap_bitwidth =
  | Sixteen
  | Thirtytwo
  | Sixtyfour

type initialization_or_assignment =
  | Initialization
  | Assignment

type vec128_type =
  | Int8x16
  | Int16x8
  | Int32x4
  | Int64x2
  | Float16x8
  | Float32x4
  | Float64x2

type vec256_type =
  | Int8x32
  | Int16x16
  | Int32x8
  | Int64x4
  | Float16x16
  | Float32x8
  | Float64x4

type vec512_type =
  | Int8x64
  | Int16x32
  | Int32x16
  | Int64x8
  | Float16x32
  | Float32x16
  | Float64x8

type float_width =
  | Float64
  | Float32

type vector_width =
  | Vec128
  | Vec256
  | Vec512

type memory_chunk =
  | Byte_unsigned
  | Byte_signed
  | Sixteen_unsigned
  | Sixteen_signed
  | Thirtytwo_unsigned
  | Thirtytwo_signed
  | Word_static_block
  | Word_code_pointer
  | Word_out_of_heap_data_pointer
  | Word_int
  | Word_tagged_int
  | Word_mask
  | Word_val
  | Single of { reg : float_width }
  | Double
  | Onetwentyeight_unaligned
  | Onetwentyeight_aligned
  | Twofiftysix_unaligned
  | Twofiftysix_aligned
  | Fivetwelve_unaligned
  | Fivetwelve_aligned

let size_of_memory_chunk : memory_chunk -> int = function
  | Byte_unsigned | Byte_signed -> 1
  | Sixteen_unsigned | Sixteen_signed -> 2
  | Thirtytwo_unsigned | Thirtytwo_signed | Single _ -> 4
  | Word_int | Word_tagged_int | Word_static_block | Word_code_pointer
  | Word_out_of_heap_data_pointer | Word_mask | Word_val | Double ->
    8
  | Onetwentyeight_unaligned | Onetwentyeight_aligned -> 16
  | Twofiftysix_unaligned | Twofiftysix_aligned -> 32
  | Fivetwelve_unaligned | Fivetwelve_aligned -> 64

(* XXX jrayman: Change [Word_int] to [Word_int64]. *)
let machtype_of_memory_chunk : memory_chunk -> machtype = function
  | Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
  | Thirtytwo_unsigned | Thirtytwo_signed | Word_int ->
    typ_naked_int
  | Word_tagged_int -> typ_tagged_int
  | Word_val -> typ_val
  | Word_static_block -> typ_static_block
  | Word_code_pointer -> typ_code_pointer
  | Word_out_of_heap_data_pointer -> typ_out_of_heap_data_pointer
  | Word_mask -> typ_mask
  | Single { reg = Float64 } | Double -> typ_float
  | Single { reg = Float32 } -> typ_float32
  | Onetwentyeight_unaligned | Onetwentyeight_aligned -> typ_vec128
  | Twofiftysix_unaligned | Twofiftysix_aligned -> typ_vec256
  | Fivetwelve_unaligned | Fivetwelve_aligned -> typ_vec512

type reinterpret_cast =
  | Int64_of_value
  | Int64_of_pointer
  | Value_of_int64
  | Pointer_of_int64
  | Int64_of_tagged_int
  | Tagged_int_of_int64
  | Float_of_float32
  | Float32_of_float
  | Float_of_int64
  | Int64_of_float
  | Float32_of_int32
  | Int32_of_float32
  | Mask_of_int64
  | Int64_of_mask
  | V128_of_vec of vector_width
  | V256_of_vec of vector_width
  | V512_of_vec of vector_width

type int_conv =
  { src : int_width;
    dst : int_width;
    signedness : Scalar.Signedness.t
  }

type static_cast =
  | Int_conv of int_conv
  | Tagged_int_of_int64
  | Int63_of_tagged_int
  | Float_of_int64 of float_width
  | Int64_of_float of float_width
  | Float_of_float32
  | Float32_of_float
  | V128_of_scalar of vec128_type
  | Scalar_of_v128 of vec128_type
  | V256_of_scalar of vec256_type
  | Scalar_of_v256 of vec256_type
  | V512_of_scalar of vec512_type
  | Scalar_of_v512 of vec512_type

type int_conv_class =
  | Sign_extend of int_width
  | Zero_extend of int_width
  | Identity

let class_of_int_conv { src; dst; signedness } =
  let src_bits = bits_of_int_width src in
  let dst_bits = bits_of_int_width dst in
  if src_bits = dst_bits
  then Identity
  else if src_bits > dst_bits
  then Sign_extend dst
  else match signedness with Signed -> Identity | Unsigned -> Zero_extend src

module Alloc_mode = struct
  type t =
    | Heap
    | Local

  let equal t1 t2 =
    match t1, t2 with
    | Heap, Heap -> true
    | Local, Local -> true
    | Heap, Local -> false
    | Local, Heap -> false

  let print ppf t =
    match t with
    | Heap -> Format.fprintf ppf "Heap"
    | Local -> Format.fprintf ppf "Local"

  let is_local = function Heap -> false | Local -> true

  let is_heap = function Heap -> true | Local -> false
end

type alloc_block_kind =
  | Alloc_block_kind_other
  | Alloc_block_kind_closure
  | Alloc_block_kind_float
  | Alloc_block_kind_float32
  | Alloc_block_kind_vec128
  | Alloc_block_kind_vec256
  | Alloc_block_kind_vec512
  | Alloc_block_kind_mask
  | Alloc_block_kind_boxed_int of Primitive.boxed_integer
  | Alloc_block_kind_float_array
  | Alloc_block_kind_float32_u_array
  | Alloc_block_kind_int_u_array
  | Alloc_block_kind_int8_u_array
  | Alloc_block_kind_int16_u_array
  | Alloc_block_kind_int32_u_array
  | Alloc_block_kind_int64_u_array
  | Alloc_block_kind_vec128_u_array
  | Alloc_block_kind_vec256_u_array
  | Alloc_block_kind_vec512_u_array
  | Alloc_block_kind_mask_u_array

let equal_alloc_block_kind left right =
  match left, right with
  | Alloc_block_kind_other, Alloc_block_kind_other
  | Alloc_block_kind_closure, Alloc_block_kind_closure
  | Alloc_block_kind_float, Alloc_block_kind_float
  | Alloc_block_kind_float32, Alloc_block_kind_float32
  | Alloc_block_kind_vec128, Alloc_block_kind_vec128
  | Alloc_block_kind_vec256, Alloc_block_kind_vec256
  | Alloc_block_kind_vec512, Alloc_block_kind_vec512
  | Alloc_block_kind_mask, Alloc_block_kind_mask
  | Alloc_block_kind_float_array, Alloc_block_kind_float_array
  | Alloc_block_kind_float32_u_array, Alloc_block_kind_float32_u_array
  | Alloc_block_kind_int_u_array, Alloc_block_kind_int_u_array
  | Alloc_block_kind_int8_u_array, Alloc_block_kind_int8_u_array
  | Alloc_block_kind_int16_u_array, Alloc_block_kind_int16_u_array
  | Alloc_block_kind_int32_u_array, Alloc_block_kind_int32_u_array
  | Alloc_block_kind_int64_u_array, Alloc_block_kind_int64_u_array
  | Alloc_block_kind_vec128_u_array, Alloc_block_kind_vec128_u_array
  | Alloc_block_kind_vec256_u_array, Alloc_block_kind_vec256_u_array
  | Alloc_block_kind_vec512_u_array, Alloc_block_kind_vec512_u_array
  | Alloc_block_kind_mask_u_array, Alloc_block_kind_mask_u_array ->
    true
  | Alloc_block_kind_boxed_int left_bi, Alloc_block_kind_boxed_int right_bi ->
    Primitive.equal_boxed_integer left_bi right_bi
  | ( ( Alloc_block_kind_other | Alloc_block_kind_closure
      | Alloc_block_kind_float | Alloc_block_kind_float32
      | Alloc_block_kind_vec128 | Alloc_block_kind_vec256
      | Alloc_block_kind_vec512 | Alloc_block_kind_mask
      | Alloc_block_kind_boxed_int _ | Alloc_block_kind_float_array
      | Alloc_block_kind_float32_u_array | Alloc_block_kind_int_u_array
      | Alloc_block_kind_int8_u_array | Alloc_block_kind_int16_u_array
      | Alloc_block_kind_int32_u_array | Alloc_block_kind_int64_u_array
      | Alloc_block_kind_vec128_u_array | Alloc_block_kind_vec256_u_array
      | Alloc_block_kind_vec512_u_array | Alloc_block_kind_mask_u_array ),
      _ ) ->
    false

type alloc_dbginfo_item =
  { alloc_words : int;
    alloc_block_kind : alloc_block_kind;
    alloc_dbg : Debuginfo.t
  }

let equal_alloc_dbginfo_item
    { alloc_words = left_alloc_words;
      alloc_block_kind = left_alloc_block_kind;
      alloc_dbg = left_alloc_dbg
    }
    { alloc_words = right_alloc_words;
      alloc_block_kind = right_alloc_block_kind;
      alloc_dbg = right_alloc_dbg
    } =
  Int.equal left_alloc_words right_alloc_words
  && equal_alloc_block_kind left_alloc_block_kind right_alloc_block_kind
  && Debuginfo.compare left_alloc_dbg right_alloc_dbg = 0

type alloc_dbginfo = alloc_dbginfo_item list

let equal_alloc_dbginfo left right =
  List.equal equal_alloc_dbginfo_item left right

type operation =
  | Capply of
      { result_type : machtype;
        region : Lambda.region_close;
        callees : symbol list option;
        returns : bool
      }
  | Cextcall of
      { func : string;
        ty : machtype;
        ty_args : exttype list;
        alloc : bool;
        builtin : bool;
        returns : bool;
        effects : effects;
        coeffects : coeffects
      }
  | Cload of
      { memory_chunk : memory_chunk;
        mutability : Asttypes.mutable_flag;
        is_atomic : bool
      }
  | Calloc of Alloc_mode.t * alloc_block_kind
  | Cstore of memory_chunk * initialization_or_assignment
  | Caddi
  | Csubi
  | Cmuli
  | Cmulhi of { signed : bool }
  | Cdivi of { signed : bool }
  | Cmodi of { signed : bool }
  | Caddi128
  | Csubi128
  | Cmuli64 of { signed : bool }
  | Cand
  | Cor
  | Cxor
  | Cnot
  | Clsl
  | Clsr
  | Casr
  | Cbswap of { bitwidth : bswap_bitwidth }
  | Ccsel of machtype
  | Cclz
  | Cctz
  | Cpopcnt
  | Cprefetch of
      { is_write : bool;
        locality : prefetch_temporal_locality_hint
      }
  | Catomic of
      { op : atomic_op;
        size : atomic_bitwidth
      }
  | Ccmpi of integer_comparison
  | Caddv
  | Cadda
  | Cadd_pointer
  | Cnegf of float_width
  | Cabsf of float_width
  | Caddf of float_width
  | Csubf of float_width
  | Cmulf of float_width
  | Cdivf of float_width
  | Cpackf32
  | Creinterpret_cast of reinterpret_cast
  | Cstatic_cast of static_cast
  | Ccmpf of float_width * float_comparison
  | Craise of Lambda.raise_kind
  | Cprobe of
      { name : string;
        handler_code_sym : string;
        enabled_at_init : bool
      }
  | Cprobe_is_enabled of
      { name : string;
        enabled_at_init : bool option
      }
  | Copaque of machtype
  | Cbeginregion
  | Cendregion
  | Ctuple_field of int * machtype array
  | Cdls_get
  | Ctls_get
  | Cdomain_index
  | Cthread_self_id
  | Cpoll
  | Cpause

type vec128_bits =
  { word0 : int64; (* Least significant *)
    word1 : int64
  }

type vec256_bits =
  { word0 : int64; (* Least significant *)
    word1 : int64;
    word2 : int64;
    word3 : int64
  }

type vec512_bits =
  { word0 : int64; (* Least significant *)
    word1 : int64;
    word2 : int64;
    word3 : int64;
    word4 : int64;
    word5 : int64;
    word6 : int64;
    word7 : int64
  }

let global_symbol ~ty sym_name =
  { sym_name; sym_global = Global; sym_type = ty }

let local_symbol ~ty sym_name = { sym_name; sym_global = Local; sym_type = ty }

type ccatch_flag =
  | Normal
  | Recursive
  | Exn_handler

type static_handler =
  { label : static_label;
    params : (Backend_var.With_provenance.t * machtype) list;
    body : expression;
    dbg : Debuginfo.t;
    is_cold : bool
  }

and expression =
  | Cconst_int of int * Debuginfo.t
  | Cconst_natint of nativeint * Debuginfo.t
  | Cconst_tagged_int of int * Debuginfo.t
  | Cconst_float32 of int32 * Debuginfo.t
  | Cconst_float of float * Debuginfo.t
  | Cconst_vec128 of vec128_bits * Debuginfo.t
  | Cconst_vec256 of vec256_bits * Debuginfo.t
  | Cconst_vec512 of vec512_bits * Debuginfo.t
  | Cconst_mask of int64 * Debuginfo.t
  | Cconst_symbol of symbol * Debuginfo.t
  | Cvar of Backend_var.t
  | Clet of Backend_var.With_provenance.t * expression * expression
  | Cphantom_let of
      Backend_var.With_provenance.t * phantom_defining_expr option * expression
  | Cname_for_debugger of Backend_var.With_provenance.t * expression
  | Ctuple of expression list
  | Cop of operation * expression list * Debuginfo.t
  | Csequence of expression * expression
  | Cifthenelse of
      expression
      * Debuginfo.t
      * Branch_annotations.t
      * expression
      * Debuginfo.t
      * Branch_annotations.t
      * expression
      * Debuginfo.t
  | Cswitch of
      expression
      * int array
      * (expression * Debuginfo.t * Branch_annotations.t) array
      * Debuginfo.t
  | Ccatch of ccatch_flag * static_handler list * expression
  | Cexit of exit_label * expression list * trap_action list
  | Cinvalid of
      { message : string;
        symbol : symbol
      }

type codegen_option =
  | Reduce_code_size
  | No_CSE
  | Use_linscan_regalloc
  | Use_regalloc of Clflags.Register_allocator.t
  | Use_regalloc_param of string list
  | Cold
  | Assume_zero_alloc of
      { strict : bool;
        never_returns_normally : bool;
        never_raises : bool;
        loc : Location.t
      }
  | Check_zero_alloc of
      { strict : bool;
        loc : Location.t;
        custom_error_msg : string option
      }

type fundecl =
  { fun_name : symbol;
    fun_args : (Backend_var.With_provenance.t * machtype) list;
    fun_body : expression;
    fun_codegen_options : codegen_option list;
    fun_poll : Lambda.poll_attribute;
    fun_dbg : Debuginfo.t;
    fun_ret_type : machtype
  }

type data_item =
  | Cdefine_symbol of symbol
  | Cint8 of int
  | Cint16 of int
  | Cint32 of nativeint
  | Cint of nativeint
  | Csingle of int32
  | Cdouble of float
  | Cvec128 of vec128_bits
  | Cvec256 of vec256_bits
  | Cvec512 of vec512_bits
  | Csymbol_address of symbol
  | Csymbol_offset of symbol * int
  | Cstring of string
  | Cskip of int
  | Calign of int

type phrase =
  | Cfunction of fundecl
  | Cdata of data_item list

let ccatch (i, ids, e1, e2, dbg, is_cold) =
  Ccatch (Normal, [{ label = i; params = ids; body = e2; dbg; is_cold }], e1)

let ctrywith (body, lbl, id, extra_args, handler, dbg) =
  Ccatch
    ( Exn_handler,
      [ { label = lbl;
          params = (id, typ_val) :: extra_args;
          body = handler;
          dbg;
          is_cold = false
        } ],
      body )

let reset () = Label.reset ()

let iter_shallow_tail f = function
  | Clet (_, _, body) | Cphantom_let (_, _, body) | Cname_for_debugger (_, body)
    ->
    f body;
    true
  | Cifthenelse
      (_cond, _ifso_dbg, _ifso_p, ifso, _ifnot_dbg, _ifnot_p, ifnot, _dbg) ->
    f ifso;
    f ifnot;
    true
  | Csequence (_e1, e2) ->
    f e2;
    true
  | Cswitch (_e, _tbl, el, _dbg') ->
    Array.iter (fun (e, _dbg, _annots) -> f e) el;
    true
  | Ccatch (_flag, handlers, body) ->
    List.iter (fun { body = h; _ } -> f h) handlers;
    f body;
    true
  | Cexit _ | Cop (Craise _, _, _) | Cinvalid _ -> true
  | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
  | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _ | Cconst_vec512 _
  | Cconst_mask _ | Cconst_symbol _ | Cvar _ | Ctuple _
  | Cop
      ( ( Calloc _ | Caddi | Csubi | Cmuli | Cdivi _ | Cmodi _ | Caddi128
        | Csubi128 | Cmuli64 _ | Cand | Cor | Cxor | Cnot | Clsl | Clsr | Casr
        | Cpopcnt | Caddv | Cadda | Cadd_pointer | Cpackf32 | Copaque _
        | Cbeginregion | Cendregion | Cdls_get | Ctls_get | Cdomain_index
        | Cthread_self_id | Cpoll | Cpause | Capply _ | Cextcall _ | Cload _
        | Cstore (_, _)
        | Cmulhi _ | Cbswap _ | Ccsel _ | Cclz | Cctz | Cprefetch _ | Catomic _
        | Ccmpi _ | Cnegf _ | Cabsf _ | Caddf _ | Csubf _ | Cmulf _ | Cdivf _
        | Creinterpret_cast _ | Cstatic_cast _
        | Ccmpf (_, _)
        | Cprobe _ | Cprobe_is_enabled _
        | Ctuple_field (_, _) ),
        _,
        _ ) ->
    false

let map_shallow_tail f = function
  | Clet (id, exp, body) -> Clet (id, exp, f body)
  | Cphantom_let (id, exp, body) -> Cphantom_let (id, exp, f body)
  | Cname_for_debugger (var, body) -> Cname_for_debugger (var, f body)
  | Cifthenelse (cond, ifso_dbg, ifso_p, ifso, ifnot_dbg, ifnot_p, ifnot, dbg)
    ->
    Cifthenelse
      (cond, ifso_dbg, ifso_p, f ifso, ifnot_dbg, ifnot_p, f ifnot, dbg)
  | Csequence (e1, e2) -> Csequence (e1, f e2)
  | Cswitch (e, tbl, el, dbg') ->
    Cswitch
      (e, tbl, Array.map (fun (e, dbg, annots) -> f e, dbg, annots) el, dbg')
  | Ccatch (flag, handlers, body) ->
    let map_h { label; params; body = handler; dbg; is_cold } =
      { label; params; body = f handler; dbg; is_cold }
    in
    Ccatch (flag, List.map map_h handlers, f body)
  | (Cexit _ | Cop (Craise _, _, _) | Cinvalid _) as cmm -> cmm
  | ( Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
    | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _ | Cconst_vec512 _
    | Cconst_mask _ | Cconst_symbol _ | Cvar _ | Ctuple _
    | Cop
        ( ( Calloc _ | Caddi | Csubi | Cmuli | Cdivi _ | Cmodi _ | Caddi128
          | Csubi128 | Cmuli64 _ | Cand | Cor | Cxor | Cnot | Clsl | Clsr | Casr
          | Cpopcnt | Caddv | Cadda | Cadd_pointer | Cpackf32 | Copaque _
          | Cbeginregion | Cendregion | Cdls_get | Ctls_get | Cdomain_index
          | Cthread_self_id | Cpoll | Cpause | Capply _ | Cextcall _ | Cload _
          | Cstore (_, _)
          | Cmulhi _ | Cbswap _ | Ccsel _ | Cclz | Cctz | Cprefetch _
          | Catomic _ | Ccmpi _ | Cnegf _ | Cabsf _ | Caddf _ | Csubf _
          | Cmulf _ | Cdivf _ | Creinterpret_cast _ | Cstatic_cast _
          | Ccmpf (_, _)
          | Cprobe _ | Cprobe_is_enabled _
          | Ctuple_field (_, _) ),
          _,
          _ ) ) as cmm ->
    cmm

let map_tail f =
  let rec loop = function
    | ( Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
      | Cconst_float _ | Cconst_symbol _ | Cconst_vec128 _ | Cconst_vec256 _
      | Cconst_vec512 _ | Cconst_mask _ | Cvar _ | Ctuple _ | Cop _ ) as c ->
      f c
    | ( Cexit _ | Cinvalid _
      | Clet (_, _, _)
      | Cphantom_let (_, _, _)
      | Cname_for_debugger _
      | Csequence (_, _)
      | Cifthenelse (_, _, _, _, _, _, _, _)
      | Cswitch (_, _, _, _)
      | Ccatch (_, _, _) ) as cmm ->
      map_shallow_tail loop cmm
  in
  loop

let iter_shallow f = function
  | Clet (_id, e1, e2) ->
    f e1;
    f e2
  | Cphantom_let (_id, _de, e) -> f e
  | Cname_for_debugger (_var, e) -> f e
  | Ctuple el -> List.iter f el
  | Cop (_op, el, _dbg) -> List.iter f el
  | Csequence (e1, e2) ->
    f e1;
    f e2
  | Cifthenelse
      (cond, _ifso_dbg, _ifso_p, ifso, _ifnot_dbg, _ifnot_p, ifnot, _dbg) ->
    f cond;
    f ifso;
    f ifnot
  | Cswitch (e, _ia, ea, _dbg) ->
    f e;
    Array.iter (fun (e, _, _) -> f e) ea
  | Ccatch (_f, hl, body) ->
    let iter_h { body = handler; _ } = f handler in
    List.iter iter_h hl;
    f body
  | Cexit (_n, el, _traps) -> List.iter f el
  | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
  | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _ | Cconst_vec512 _
  | Cconst_mask _ | Cconst_symbol _ | Cvar _ | Cinvalid _ ->
    ()

let contains_debug_only_constructs expr =
  let exception Found in
  let rec check expr =
    match expr with
    | Cphantom_let _ | Cname_for_debugger _ -> raise Found
    | Clet _ | Ctuple _ | Cop _ | Csequence _ | Cifthenelse _ | Cswitch _
    | Ccatch _ | Cexit _ | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _
    | Cconst_float32 _ | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _
    | Cconst_vec512 _ | Cconst_mask _ | Cconst_symbol _ | Cvar _ | Cinvalid _ ->
      iter_shallow check expr
  in
  try
    check expr;
    false
  with Found -> true

let rank_machtype_component : machtype_component -> int = function
  | Val -> 0
  | Addr -> 1
  | Tagged_int -> 2
  | Naked_int -> 3
  | Float -> 4
  | Vec128 -> 5
  | Vec256 -> 6
  | Vec512 -> 7
  | Mask -> 8
  | Float32 -> 9
  | Valx2 -> 10
  | Code_pointer -> 11
  | Static_block -> 12
  | Out_of_heap_data_pointer -> 13

let compare_machtype_component
    (( Val | Addr | Tagged_int | Naked_int | Float | Vec128 | Vec256 | Vec512
     | Mask | Float32 | Valx2 | Static_block | Code_pointer
     | Out_of_heap_data_pointer ) as left :
      machtype_component) (right : machtype_component) =
  rank_machtype_component left - rank_machtype_component right

let equal_machtype_component
    (( Val | Addr | Tagged_int | Naked_int | Float | Vec128 | Vec256 | Vec512
     | Mask | Float32 | Valx2 | Static_block | Code_pointer
     | Out_of_heap_data_pointer ) as left :
      machtype_component) (right : machtype_component) =
  rank_machtype_component left = rank_machtype_component right

let equal_machtype left right =
  Misc.Stdlib.Array.equal equal_machtype_component left right

let equal_symbol left right =
  String.equal left.sym_name right.sym_name
  && equal_is_global left.sym_global right.sym_global
  && equal_machtype left.sym_type right.sym_type

let equal_exttype
    (( XInt | XInt8 | XInt16 | XInt32 | XInt64 | XMask | XFloat32 | XFloat
     | XVec128 | XVec256 | XVec512 | XDummy_int | XDummy_float | XFat_pointer )
     as left) right =
  (* we can use polymorphic compare as long as exttype is all constant
     constructors *)
  Stdlib.( = ) left right

let equal_vec128_type v1 v2 =
  match v1, v2 with
  | Int8x16, Int8x16 -> true
  | Int16x8, Int16x8 -> true
  | Int32x4, Int32x4 -> true
  | Int64x2, Int64x2 -> true
  | Float16x8, Float16x8 -> true
  | Float32x4, Float32x4 -> true
  | Float64x2, Float64x2 -> true
  | ( (Int8x16 | Int16x8 | Int32x4 | Int64x2 | Float16x8 | Float32x4 | Float64x2),
      _ ) ->
    false

let equal_vec256_type v1 v2 =
  match v1, v2 with
  | Int8x32, Int8x32 -> true
  | Int16x16, Int16x16 -> true
  | Int32x8, Int32x8 -> true
  | Int64x4, Int64x4 -> true
  | Float16x16, Float16x16 -> true
  | Float32x8, Float32x8 -> true
  | Float64x4, Float64x4 -> true
  | ( ( Int8x32 | Int16x16 | Int32x8 | Int64x4 | Float16x16 | Float32x8
      | Float64x4 ),
      _ ) ->
    false

let equal_vec512_type v1 v2 =
  match v1, v2 with
  | Int8x64, Int8x64 -> true
  | Int16x32, Int16x32 -> true
  | Int32x16, Int32x16 -> true
  | Int64x8, Int64x8 -> true
  | Float16x32, Float16x32 -> true
  | Float32x16, Float32x16 -> true
  | Float64x8, Float64x8 -> true
  | ( ( Int8x64 | Int16x32 | Int32x16 | Int64x8 | Float16x32 | Float32x16
      | Float64x8 ),
      _ ) ->
    false

let equal_float_width left right =
  match left, right with
  | Float64, Float64 -> true
  | Float32, Float32 -> true
  | (Float32 | Float64), _ -> false

let equal_vector_width left right =
  match left, right with
  | Vec128, Vec128 -> true
  | Vec256, Vec256 -> true
  | Vec512, Vec512 -> true
  | (Vec128 | Vec256 | Vec512), _ -> false

let equal_reinterpret_cast (left : reinterpret_cast) (right : reinterpret_cast)
    =
  match left, right with
  | Int64_of_value, Int64_of_value -> true
  | Int64_of_pointer, Int64_of_pointer -> true
  | Value_of_int64, Value_of_int64 -> true
  | Pointer_of_int64, Pointer_of_int64 -> true
  | Int64_of_tagged_int, Int64_of_tagged_int -> true
  | Tagged_int_of_int64, Tagged_int_of_int64 -> true
  | Float_of_float32, Float_of_float32 -> true
  | Float32_of_float, Float32_of_float -> true
  | Float_of_int64, Float_of_int64 -> true
  | Int64_of_float, Int64_of_float -> true
  | Float32_of_int32, Float32_of_int32 -> true
  | Int32_of_float32, Int32_of_float32 -> true
  | Mask_of_int64, Mask_of_int64 -> true
  | Int64_of_mask, Int64_of_mask -> true
  | V128_of_vec w1, V128_of_vec w2
  | V256_of_vec w1, V256_of_vec w2
  | V512_of_vec w1, V512_of_vec w2 ->
    equal_vector_width w1 w2
  | ( ( Int64_of_value | Int64_of_pointer | Value_of_int64 | Pointer_of_int64
      | Int64_of_tagged_int | Tagged_int_of_int64 | Float_of_float32
      | Float32_of_float | Float_of_int64 | Int64_of_float | Float32_of_int32
      | Int32_of_float32 | Mask_of_int64 | Int64_of_mask | V128_of_vec _
      | V256_of_vec _ | V512_of_vec _ ),
      _ ) ->
    false

let equal_static_cast (left : static_cast) (right : static_cast) =
  match left, right with
  | ( Int_conv { src = src1; dst = dst1; signedness = s1 },
      Int_conv { src = src2; dst = dst2; signedness = s2 } ) ->
    equal_int_width src1 src2 && equal_int_width dst1 dst2
    && Scalar.Signedness.equal s1 s2
  | Tagged_int_of_int64, Tagged_int_of_int64 -> true
  | Int63_of_tagged_int, Int63_of_tagged_int -> true
  | Float32_of_float, Float32_of_float -> true
  | Float_of_float32, Float_of_float32 -> true
  | Float_of_int64 f1, Float_of_int64 f2 -> equal_float_width f1 f2
  | Int64_of_float f1, Int64_of_float f2 -> equal_float_width f1 f2
  | Scalar_of_v128 v1, Scalar_of_v128 v2 -> equal_vec128_type v1 v2
  | V128_of_scalar v1, V128_of_scalar v2 -> equal_vec128_type v1 v2
  | Scalar_of_v256 v1, Scalar_of_v256 v2 -> equal_vec256_type v1 v2
  | V256_of_scalar v1, V256_of_scalar v2 -> equal_vec256_type v1 v2
  | Scalar_of_v512 v1, Scalar_of_v512 v2 -> equal_vec512_type v1 v2
  | V512_of_scalar v1, V512_of_scalar v2 -> equal_vec512_type v1 v2
  | ( ( Int_conv _ | Tagged_int_of_int64 | Int63_of_tagged_int
      | Float32_of_float | Float_of_float32 | Float_of_int64 _
      | Int64_of_float _ | Scalar_of_v128 _ | V128_of_scalar _
      | Scalar_of_v256 _ | V256_of_scalar _ | Scalar_of_v512 _
      | V512_of_scalar _ ),
      _ ) ->
    false

let equal_float_comparison left right =
  match left, right with
  | CFeq, CFeq -> true
  | CFneq, CFneq -> true
  | CFlt, CFlt -> true
  | CFnlt, CFnlt -> true
  | CFgt, CFgt -> true
  | CFngt, CFngt -> true
  | CFle, CFle -> true
  | CFnle, CFnle -> true
  | CFge, CFge -> true
  | CFnge, CFnge -> true
  | CFeq, (CFneq | CFlt | CFnlt | CFgt | CFngt | CFle | CFnle | CFge | CFnge)
  | CFneq, (CFeq | CFlt | CFnlt | CFgt | CFngt | CFle | CFnle | CFge | CFnge)
  | CFlt, (CFeq | CFneq | CFnlt | CFgt | CFngt | CFle | CFnle | CFge | CFnge)
  | CFnlt, (CFeq | CFneq | CFlt | CFgt | CFngt | CFle | CFnle | CFge | CFnge)
  | CFgt, (CFeq | CFneq | CFlt | CFnlt | CFngt | CFle | CFnle | CFge | CFnge)
  | CFngt, (CFeq | CFneq | CFlt | CFnlt | CFgt | CFle | CFnle | CFge | CFnge)
  | CFle, (CFeq | CFneq | CFlt | CFnlt | CFgt | CFngt | CFnle | CFge | CFnge)
  | CFnle, (CFeq | CFneq | CFlt | CFnlt | CFgt | CFngt | CFle | CFge | CFnge)
  | CFge, (CFeq | CFneq | CFlt | CFnlt | CFgt | CFngt | CFle | CFnle | CFnge)
  | CFnge, (CFeq | CFneq | CFlt | CFnlt | CFgt | CFngt | CFle | CFnle | CFge) ->
    false

let equal_memory_chunk left right =
  match left, right with
  | Word_tagged_int, Word_tagged_int -> true
  | Word_tagged_int, _ | _, Word_tagged_int -> false
  | Byte_unsigned, Byte_unsigned -> true
  | Byte_signed, Byte_signed -> true
  | Sixteen_unsigned, Sixteen_unsigned -> true
  | Sixteen_signed, Sixteen_signed -> true
  | Thirtytwo_unsigned, Thirtytwo_unsigned -> true
  | Thirtytwo_signed, Thirtytwo_signed -> true
  | Word_int, Word_int -> true
  | Word_static_block, Word_static_block -> true
  | Word_code_pointer, Word_code_pointer -> true
  | Word_out_of_heap_data_pointer, Word_out_of_heap_data_pointer -> true
  | Word_mask, Word_mask -> true
  | Word_val, Word_val -> true
  | Single { reg = regl }, Single { reg = regr } -> equal_float_width regl regr
  | Double, Double -> true
  | Onetwentyeight_unaligned, Onetwentyeight_unaligned -> true
  | Onetwentyeight_aligned, Onetwentyeight_aligned -> true
  | Twofiftysix_unaligned, Twofiftysix_unaligned -> true
  | Twofiftysix_aligned, Twofiftysix_aligned -> true
  | Fivetwelve_unaligned, Fivetwelve_unaligned -> true
  | Fivetwelve_aligned, Fivetwelve_aligned -> true
  | ( Byte_unsigned,
      ( Byte_signed | Sixteen_unsigned | Sixteen_signed | Thirtytwo_unsigned
      | Thirtytwo_signed | Word_int | Word_static_block | Word_code_pointer
      | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
      | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Byte_signed,
      ( Byte_unsigned | Sixteen_unsigned | Sixteen_signed | Thirtytwo_unsigned
      | Thirtytwo_signed | Word_int | Word_static_block | Word_code_pointer
      | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
      | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Sixteen_unsigned,
      ( Byte_unsigned | Byte_signed | Sixteen_signed | Thirtytwo_unsigned
      | Thirtytwo_signed | Word_int | Word_static_block | Word_code_pointer
      | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
      | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Sixteen_signed,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Thirtytwo_unsigned
      | Thirtytwo_signed | Word_int | Word_static_block | Word_code_pointer
      | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
      | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Thirtytwo_unsigned,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_signed | Word_int | Word_static_block | Word_code_pointer
      | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
      | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Thirtytwo_signed,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Word_int | Word_static_block | Word_code_pointer
      | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
      | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Word_int,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Word_val
      | Single _ | Double | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Word_static_block,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_code_pointer
      | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
      | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Word_code_pointer,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
      | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Word_out_of_heap_data_pointer,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_mask | Word_val | Single _ | Double
      | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Word_mask,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_val | Single _
      | Double | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Word_val,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Single _
      | Double | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Double,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Word_val
      | Single _ | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) )
  | ( Onetwentyeight_unaligned,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Word_val
      | Single _ | Double | Onetwentyeight_aligned | Twofiftysix_unaligned
      | Twofiftysix_aligned | Fivetwelve_unaligned | Fivetwelve_aligned ) )
  | ( Onetwentyeight_aligned,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Word_val
      | Single _ | Double | Onetwentyeight_unaligned | Twofiftysix_unaligned
      | Twofiftysix_aligned | Fivetwelve_unaligned | Fivetwelve_aligned ) )
  | ( Twofiftysix_unaligned,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Word_val
      | Single _ | Double | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_aligned | Fivetwelve_unaligned | Fivetwelve_aligned ) )
  | ( Twofiftysix_aligned,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Word_val
      | Single _ | Double | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Fivetwelve_unaligned | Fivetwelve_aligned ) )
  | ( Fivetwelve_unaligned,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Word_val
      | Single _ | Double | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_aligned ) )
  | ( Fivetwelve_aligned,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Word_val
      | Single _ | Double | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned ) )
  | ( Single _,
      ( Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
      | Thirtytwo_unsigned | Thirtytwo_signed | Word_int | Word_static_block
      | Word_code_pointer | Word_out_of_heap_data_pointer | Word_mask | Word_val
      | Double | Onetwentyeight_unaligned | Onetwentyeight_aligned
      | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
      | Fivetwelve_aligned ) ) ->
    false

let equal_integer_comparison = Scalar.Integer_comparison.equal

let caml_flambda2_invalid = "caml_flambda2_invalid"

let is_val (m : machtype_component) =
  match m with
  | Val -> true
  | Addr | Tagged_int | Naked_int | Float | Vec128 | Vec256 | Vec512 | Mask
  | Float32 | Valx2 | Static_block | Code_pointer | Out_of_heap_data_pointer ->
    false

let is_int (m : machtype_component) =
  match m with
  | Tagged_int | Naked_int -> true
  | Addr | Val | Float | Vec128 | Vec256 | Vec512 | Mask | Float32 | Valx2
  | Static_block | Code_pointer | Out_of_heap_data_pointer ->
    false

let is_addr (m : machtype_component) =
  match m with
  | Addr -> true
  | Val | Tagged_int | Naked_int | Float | Vec128 | Vec256 | Vec512 | Mask
  | Float32 | Valx2 | Static_block | Code_pointer | Out_of_heap_data_pointer ->
    false

let is_exn_handler (flag : ccatch_flag) =
  match flag with Exn_handler -> true | Normal | Recursive -> false

let equal_exit_label (lbl1 : exit_label) (lbl2 : exit_label) =
  match lbl1, lbl2 with
  | Return_lbl, Return_lbl -> true
  | Lbl lbl1, Lbl lbl2 -> Static_label.equal lbl1 lbl2
  | Return_lbl, Lbl _ | Lbl _, Return_lbl -> false

(* TEST
 flags = "-extension small_numbers -extension simd_beta";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-external/builtin_primitive_layouts.ml, an expect test. *)

(* The C functions of the externals are an existing function of the runtime,
   [caml_obj_dup], rather than made-up names: oxpect links the test, and
   including an external in a module refers to its C function. *)

(* Built-in primitives whose arguments and results have fixed layouts accept
   declarations with exactly those layouts. Each declaration below uses the
   layouts the primitive is implemented with, so it is accepted. *)

(* Array accesses indexed by unboxed integers: the index has the layout of
   its type, the array and the result (or the value stored) are values. *)
external get : 'a array -> int64_u -> 'a = "%array_safe_get_indexed_by_int64#"
[%%expect.type {|
external get : 'a array -> int64_u -> 'a
  = "%array_safe_get_indexed_by_int64#"
|}]
external set : 'a array -> int64_u -> 'a -> unit
  = "%array_safe_set_indexed_by_int64#"
[%%expect.type {|
external set : 'a array -> int64_u -> 'a -> unit
  = "%array_safe_set_indexed_by_int64#"
|}]
external set : 'a array -> int64_u -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int64#"
[%%expect.type {|
external set : 'a array -> int64_u -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int64#"
|}]
external get : 'a array -> int32_u -> 'a = "%array_safe_get_indexed_by_int32#"
[%%expect.type {|
external get : 'a array -> int32_u -> 'a
  = "%array_safe_get_indexed_by_int32#"
|}]
external set : 'a array -> int32_u -> 'a -> unit
  = "%array_safe_set_indexed_by_int32#"
[%%expect.type {|
external set : 'a array -> int32_u -> 'a -> unit
  = "%array_safe_set_indexed_by_int32#"
|}]
external get : 'a array -> int32_u -> 'a
  = "%array_unsafe_get_indexed_by_int32#"
[%%expect.type {|
external get : 'a array -> int32_u -> 'a
  = "%array_unsafe_get_indexed_by_int32#"
|}]
external set : 'a array -> int32_u -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int32#"
[%%expect.type {|
external set : 'a array -> int32_u -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int32#"
|}]
external get : 'a array -> int16# -> 'a = "%array_safe_get_indexed_by_int16#"
[%%expect.type {|
external get : 'a array -> int16# -> 'a = "%array_safe_get_indexed_by_int16#"
|}]
external set : 'a array -> int16# -> 'a -> unit
  = "%array_safe_set_indexed_by_int16#"
[%%expect.type {|
external set : 'a array -> int16# -> 'a -> unit
  = "%array_safe_set_indexed_by_int16#"
|}]
external get : 'a array -> int16# -> 'a
  = "%array_unsafe_get_indexed_by_int16#"
[%%expect.type {|
external get : 'a array -> int16# -> 'a
  = "%array_unsafe_get_indexed_by_int16#"
|}]
external set : 'a array -> int16# -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int16#"
[%%expect.type {|
external set : 'a array -> int16# -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int16#"
|}]
external get : 'a array -> int8# -> 'a = "%array_safe_get_indexed_by_int8#"
[%%expect.type {|
external get : 'a array -> int8# -> 'a = "%array_safe_get_indexed_by_int8#"
|}]
external set : 'a array -> int8# -> 'a -> unit
  = "%array_safe_set_indexed_by_int8#"
[%%expect.type {|
external set : 'a array -> int8# -> 'a -> unit
  = "%array_safe_set_indexed_by_int8#"
|}]
external get : 'a array -> int8# -> 'a = "%array_unsafe_get_indexed_by_int8#"
[%%expect.type {|
external get : 'a array -> int8# -> 'a = "%array_unsafe_get_indexed_by_int8#"
|}]
external set : 'a array -> int8# -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int8#"
[%%expect.type {|
external set : 'a array -> int8# -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int8#"
|}]
external get : 'a array -> nativeint_u -> 'a
  = "%array_safe_get_indexed_by_nativeint#"
[%%expect.type {|
external get : 'a array -> nativeint_u -> 'a
  = "%array_safe_get_indexed_by_nativeint#"
|}]
external set : 'a array -> nativeint_u -> 'a -> unit
  = "%array_safe_set_indexed_by_nativeint#"
[%%expect.type {|
external set : 'a array -> nativeint_u -> 'a -> unit
  = "%array_safe_set_indexed_by_nativeint#"
|}]
external get : 'a array -> nativeint_u -> 'a
  = "%array_unsafe_get_indexed_by_nativeint#"
[%%expect.type {|
external get : 'a array -> nativeint_u -> 'a
  = "%array_unsafe_get_indexed_by_nativeint#"
|}]
external set : 'a array -> nativeint_u -> 'a -> unit
  = "%array_unsafe_set_indexed_by_nativeint#"
[%%expect.type {|
external set : 'a array -> nativeint_u -> 'a -> unit
  = "%array_unsafe_set_indexed_by_nativeint#"
|}]


external make : int -> 'a array = "%makearray_dynamic_uninit"
[%%expect.type {|
external make : int -> 'a array = "%makearray_dynamic_uninit"
|}]


(* Block indices into arrays: the index argument has the layout of its type,
   and an index has layout [bits64]. *)
external idx : int -> ('a array, 'a) idx_mut = "%unsafe_array_idx"
[%%expect.type {|
external idx : int -> ('a array, 'a) idx_mut = "%unsafe_array_idx"
|}]
external idx : int8# -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_int8#"
[%%expect.type {|
external idx : int8# -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_int8#"
|}]
external idx : int16# -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_int16#"
[%%expect.type {|
external idx : int16# -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_int16#"
|}]
external idx : int32_u -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_int32#"
[%%expect.type {|
external idx : int32_u -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_int32#"
|}]
external idx : int64_u -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_int64#"
[%%expect.type {|
external idx : int64_u -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_int64#"
|}]
external idx : nativeint_u -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_nativeint#"
[%%expect.type {|
external idx : nativeint_u -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx_indexed_by_nativeint#"
|}]


(* Atomic accesses through a block and an index into it. *)
external get : 'a -> ('a, 'b) idx_atomic -> 'b = "%atomic_load_idx"
[%%expect.type {|
external get : 'a -> ('a, 'b) idx_atomic -> 'b = "%atomic_load_idx"
|}]
external set : 'a -> ('a, 'b) idx_atomic -> 'b -> unit = "%atomic_set_idx"
[%%expect.type {|
external set : 'a -> ('a, 'b) idx_atomic -> 'b -> unit = "%atomic_set_idx"
|}]
external exchange : 'a -> ('a, 'b) idx_atomic -> 'b -> 'b
  = "%atomic_exchange_idx"
[%%expect.type {|
external exchange : 'a -> ('a, 'b) idx_atomic -> 'b -> 'b
  = "%atomic_exchange_idx"
|}]
external cas : 'a -> ('a, 'b) idx_atomic -> 'b -> 'b -> bool
  = "%atomic_cas_idx"
[%%expect.type {|
external cas : 'a -> ('a, 'b) idx_atomic -> 'b -> 'b -> bool
  = "%atomic_cas_idx"
|}]
external compare_exchange : 'a -> ('a, 'b) idx_atomic -> 'b -> 'b -> 'b
  = "%atomic_compare_exchange_idx"
[%%expect.type {|
external compare_exchange : 'a -> ('a, 'b) idx_atomic -> 'b -> 'b -> 'b
  = "%atomic_compare_exchange_idx"
|}]
external fetch_add : 'a -> ('a, int) idx_atomic -> int -> int
  = "%atomic_fetch_add_idx"
[%%expect.type {|
external fetch_add : 'a -> ('a, int) idx_atomic -> int -> int
  = "%atomic_fetch_add_idx"
|}]


(* Atomic accesses through a pointer: an unboxed pair of a block and an
   index into it. *)
type ('a, 'b) ptr = #('a * ('a, 'b) idx_atomic)
[%%expect.type {|
type ('a, 'b) ptr = #('a * ('a, 'b) idx_atomic)
|}]
external get : ('a, 'b) ptr -> 'b = "%unsafe_atomic_load_ptr"
[%%expect.type {|
external get : ('a, 'b) ptr -> 'b = "%unsafe_atomic_load_ptr"
|}]
external set : ('a, 'b) ptr -> 'b -> unit = "%unsafe_atomic_set_ptr"
[%%expect.type {|
external set : ('a, 'b) ptr -> 'b -> unit = "%unsafe_atomic_set_ptr"
|}]
external cas : ('a, 'b) ptr -> 'b -> 'b -> bool = "%unsafe_atomic_cas_ptr"
[%%expect.type {|
external cas : ('a, 'b) ptr -> 'b -> 'b -> bool = "%unsafe_atomic_cas_ptr"
|}]
external fetch_add : ('a, int) ptr -> int -> int
  = "%unsafe_atomic_fetch_add_ptr"
[%%expect.type {|
external fetch_add : ('a, int) ptr -> int -> int
  = "%unsafe_atomic_fetch_add_ptr"
|}]


(* Reads through immutable pointers, into a block or outside the heap. *)
external get : #('a * ('a, 'b) idx_imm) -> 'b = "%unsafe_get_ptr_imm"
[%%expect.type {|
external get : #('a * ('a, 'b) idx_imm) -> 'b = "%unsafe_get_ptr_imm"
|}]
external get : int64_u -> 'b = "%unsafe_get_ext_ptr_imm"
[%%expect.type {|
external get : int64_u -> 'b = "%unsafe_get_ext_ptr_imm"
|}]


(* Tagging and untagging, boxing and unboxing. *)
external self_index : unit -> int# = "%domain_index"
[%%expect.type {|
external self_index : unit -> int# = "%domain_index"
|}]
external tag : int# -> int = "%tag_int"
[%%expect.type {|
external tag : int# -> int = "%tag_int"
|}]
external untag : int8 -> int8# = "%untag_int8"
[%%expect.type {|
external untag : int8 -> int8# = "%untag_int8"
|}]
external tag : int16# -> int16 = "%tag_int16"
[%%expect.type {|
external tag : int16# -> int16 = "%tag_int16"
|}]
external untag : int16 -> int16# = "%untag_int16"
[%%expect.type {|
external untag : int16 -> int16# = "%untag_int16"
|}]
external box : int8x16# -> int8x16 = "%box_vec128"
[%%expect.type {|
external box : int8x16# -> int8x16 = "%box_vec128"
|}]
external unbox : int8x16 -> int8x16# = "%unbox_vec128"
[%%expect.type {|
external unbox : int8x16 -> int8x16# = "%unbox_vec128"
|}]
external box : int8x32# -> int8x32 = "%box_vec256"
[%%expect.type {|
external box : int8x32# -> int8x32 = "%box_vec256"
|}]
external unbox : int8x32 -> int8x32# = "%unbox_vec256"
[%%expect.type {|
external unbox : int8x32 -> int8x32# = "%unbox_vec256"
|}]
external box : int8x64# -> int8x64 = "%box_vec512"
[%%expect.type {|
external box : int8x64# -> int8x64 = "%box_vec512"
|}]
external unbox : int8x64 -> int8x64# = "%unbox_vec512"
[%%expect.type {|
external unbox : int8x64 -> int8x64# = "%unbox_vec512"
|}]
external box : mask# -> mask = "%box_mask"
[%%expect.type {|
external box : mask# -> mask = "%box_mask"
|}]
external unbox : mask -> mask# = "%unbox_mask"
[%%expect.type {|
external unbox : mask -> mask# = "%unbox_mask"
|}]


(* Vector loads from arrays. *)
external get : floatarray -> int -> int8x16# = "%caml_floatarray_get128#"
[%%expect.type {|
external get : floatarray -> int -> int8x16# = "%caml_floatarray_get128#"
|}]


(* A declaration with other layouts is rejected. *)
external tag : int -> int = "%tag_int"
[%%expect.error {|
File "_", line 1, characters 15-25:
Error: The primitive [%tag_int] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]


(* Other built-in primitives are value-only. *)
external neg : float# -> float# = "%negfloat"
[%%expect.error {|
File "_", line 1, characters 15-31:
Error: The primitive [%negfloat] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: This was expected to be a value-only primitive. You might've
      misspelled the primitive name.
|}]


(* C stubs may return an unboxed pair of non-products... (In a signature,
   as the toplevel can't link C stubs that don't exist.) *)
type ad : float64 addressable
[%%expect.type {|
type ad : float64 addressable
|}]
module type S = sig
  external f : int -> #(int * float#) = "f_byte" "caml_obj_dup"
  external g : int -> ad = "g_byte" "g"
end
[%%expect.type {|
module type S =
  sig
    external f : int -> #(int * float#) = "f_byte" "caml_obj_dup"
    external g : int -> ad = "g_byte" "g"
  end
|}]


(* ...but not a pair containing a product, *)
external f : int -> #(int * #(int * int)) = "f_byte" "caml_obj_dup"
[%%expect.type {|
external f : int -> #(int * #(int * int)) = "f_byte" "caml_obj_dup"
|}]


(* nor a product of any other size, *)
external f : int -> #(int * int * int) = "f_byte" "caml_obj_dup"
[%%expect.type {|
external f : int -> #(int * int * int) = "f_byte" "caml_obj_dup"
|}]


(* nor an [@unpacked] product. *)
external f : int -> (#(int * int) [@unpacked]) = "f_byte" "caml_obj_dup"
[%%expect.error {|
File "_", line 1, characters 13-46:
Error: The primitive [f_byte] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: The [@unpacked] attribute is not allowed on C stub returns.
|}]


(* Each of the declaration's errors is explained once. *)
external f : #(int * int) -> #(int * int * int) = "f_byte" "caml_obj_dup"
[%%expect.type {|
external f : #(int * int) -> #(int * int * int) = "f_byte" "caml_obj_dup"
|}]


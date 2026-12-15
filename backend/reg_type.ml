[@@@ocaml.warning "+a-40-41-42"]

open! Int_replace_polymorphic_compare [@@warning "-66"]

type t =
  | Gc_root
  | Derived_heap_pointer
  | Bits64
  | Static_block
  | Code_pointer
  | Out_of_heap_data_pointer
  | Float
  | Vec128
  | Vec256
  | Vec512
  | Mask
  | Float32
  | Gc_rootx2

let of_cmm_component (c : Cmm.machtype_component) =
  match c with
  | Val -> Gc_root
  | Int -> Bits64
  | Static_block -> Static_block
  | Out_of_heap_data_pointer -> Out_of_heap_data_pointer
  | Addr -> Derived_heap_pointer
  | Code_pointer -> Code_pointer
  | Float -> Float
  | Float32 -> Float32
  | Vec128 -> Vec128
  | Vec256 -> Vec256
  | Vec512 -> Vec512
  | Mask -> Mask

let of_cmm_machtype ty = Array.map of_cmm_component ty

(* [Reg.compare] falls back on this order for hardware registers aliased at
   several types, so changing it changes the iteration order of register
   sets. *)
let rank = function
  | Gc_root -> 0
  | Derived_heap_pointer -> 1
  | Bits64 -> 2
  | Float -> 3
  | Vec128 -> 4
  | Vec256 -> 5
  | Vec512 -> 6
  | Mask -> 7
  | Float32 -> 8
  | Gc_rootx2 -> 9
  | Code_pointer -> 10
  | Static_block -> 11
  | Out_of_heap_data_pointer -> 12

let compare left right = rank left - rank right

let equal left right = rank left = rank right

let to_string = function
  | Gc_root -> "Gc_root"
  | Bits64 -> "Bits64"
  | Static_block -> "Static_block"
  | Out_of_heap_data_pointer -> "Out_of_heap_data_pointer"
  | Derived_heap_pointer -> "Derived_heap_pointer"
  | Code_pointer -> "Code_pointer"
  | Float -> "Float"
  | Float32 -> "Float32"
  | Vec128 -> "Vec128"
  | Vec256 -> "Vec256"
  | Vec512 -> "Vec512"
  | Mask -> "Mask"
  | Gc_rootx2 -> "Gc_rootx2"

let print ppf t = Format.pp_print_string ppf (to_string t)

let lub_component t1 t2 =
  match t1, t2 with
  | Bits64, Bits64 -> Bits64
  | Static_block, Static_block -> Static_block
  | Static_block, (Bits64 | Gc_root) | (Bits64 | Gc_root), Static_block ->
    Gc_root
  | Static_block, Derived_heap_pointer | Derived_heap_pointer, Static_block ->
    Derived_heap_pointer
  | Bits64, Gc_root -> Gc_root
  | Bits64, Derived_heap_pointer -> Derived_heap_pointer
  | Gc_root, Bits64 -> Gc_root
  | Gc_root, Gc_root -> Gc_root
  | Gc_root, Derived_heap_pointer -> Derived_heap_pointer
  | Derived_heap_pointer, Bits64 -> Derived_heap_pointer
  | Derived_heap_pointer, Derived_heap_pointer -> Derived_heap_pointer
  | Derived_heap_pointer, Gc_root -> Derived_heap_pointer
  | Out_of_heap_data_pointer, Out_of_heap_data_pointer ->
    Out_of_heap_data_pointer
  | ( Out_of_heap_data_pointer,
      (Bits64 | Derived_heap_pointer | Gc_root | Static_block) )
  | ( (Bits64 | Derived_heap_pointer | Gc_root | Static_block),
      Out_of_heap_data_pointer ) ->
    Derived_heap_pointer
  | Code_pointer, Code_pointer -> Code_pointer
  | Float, Float -> Float
  | Float32, Float32 -> Float32
  | Vec128, Vec128 -> Vec128
  | Vec256, Vec256 -> Vec256
  | Vec512, Vec512 -> Vec512
  | Mask, Mask -> Mask
  | ( (Bits64 | Derived_heap_pointer | Gc_root | Static_block),
      (Float | Float32 | Vec128 | Vec256 | Vec512 | Mask) )
  | Code_pointer, Out_of_heap_data_pointer
  | Out_of_heap_data_pointer, Code_pointer
  | ( (Code_pointer | Out_of_heap_data_pointer),
      ( Bits64 | Derived_heap_pointer | Gc_root | Static_block | Float | Float32
      | Vec128 | Vec256 | Vec512 | Mask ) )
  | ( ( Bits64 | Derived_heap_pointer | Gc_root | Static_block | Float | Float32
      | Vec128 | Vec256 | Vec512 | Mask ),
      (Code_pointer | Out_of_heap_data_pointer) )
  | ( (Float | Float32 | Vec128 | Vec256 | Vec512 | Mask),
      (Bits64 | Derived_heap_pointer | Gc_root | Static_block) )
  | (Float | Float32 | Vec256 | Vec512 | Mask), (Vec128 | Vec256 | Vec512)
  | (Vec128 | Vec256 | Vec512), (Float | Float32 | Vec256 | Vec512 | Mask)
  | Mask, (Float | Float32)
  | (Float | Float32), Mask
  | Float32, Float
  | Float, Float32 ->
    (* Float unboxing code must be sure to avoid this case. *)
    Misc.fatal_errorf "Reg_type.lub_component: unexpected combination (%s, %s)"
      (to_string t1) (to_string t2)
  | Gc_rootx2, _ | _, Gc_rootx2 ->
    Misc.fatal_error "Reg_type.lub_component: unexpected Gc_rootx2"

let is_derived_heap_pointer = function
  | Derived_heap_pointer -> true
  | Gc_root | Bits64 | Static_block | Out_of_heap_data_pointer | Code_pointer
  | Float | Float32 | Vec128 | Vec256 | Vec512 | Mask | Gc_rootx2 ->
    false

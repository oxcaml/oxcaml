(* Equalities and comparisons of [Primitive]'s representations, through its
   interface, on values that no pair of matching externals reaches: the compiler
   only compares the representations of externals whose types are equal, so it
   never compares vectors of different widths, and doesn't use the comparison
   functions. Each law is checked on every pair; only failures are printed. *)

open Primitive

let floats = [Boxed_float64; Boxed_float32]

let vectors = [Boxed_vec128; Boxed_vec256; Boxed_vec512]

let width = function
  | Boxed_vec128 -> 128
  | Boxed_vec256 -> 256
  | Boxed_vec512 -> 512

let fail fmt = Printf.printf (fmt ^^ "\n")

(* [compare] is a total order whose equality is [equal]. *)
let check_order name ~equal ~compare xs =
  List.iteri
    (fun i x ->
      List.iteri
        (fun j y ->
          if equal x y <> (i = j) then fail "%s: equal %d %d" name i j;
          if compare x y = 0 <> (i = j)
          then fail "%s: compare %d %d is %d" name i j (compare x y);
          if Int.compare (compare x y) 0 <> -Int.compare (compare y x) 0
          then fail "%s: compare %d %d is not antisymmetric" name i j)
        xs)
    xs

let () =
  check_order "boxed float" ~equal:equal_boxed_float
    ~compare:compare_boxed_float floats;
  check_order "boxed vector" ~equal:equal_boxed_vector
    ~compare:compare_boxed_vector vectors;
  check_order "unboxed float" ~equal:equal_unboxed_float
    ~compare:compare_unboxed_float
    (List.map unboxed_float floats);
  check_order "unboxed vector" ~equal:equal_unboxed_vector
    ~compare:compare_unboxed_vector
    (List.map unboxed_vector vectors)

(* For native representations, unboxed vectors are equal when they have the same
   width (whatever their element types). *)
let () =
  List.iter
    (fun v1 ->
      List.iter
        (fun v2 ->
          if
            equal_native_repr (Unboxed_vector v1) (Unboxed_vector v2)
            <> (width v1 = width v2)
          then fail "native repr: vectors %d %d" (width v1) (width v2))
        vectors)
    vectors

let () = print_endline "done"

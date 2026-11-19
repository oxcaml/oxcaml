(* TEST
 reference = "${test_source_directory}/matching.reference";
 flags = "-extension slice_rest";
 flambda2;
 include stdlib_stable;
 include stdlib_upstream_compatible;
 {
   bytecode;
 } {
   native;
 } {
   flags += " -Oclassic";
   native;
 } {
   flags += " -O3";
   native;
 }
*)

open Stdlib_stable
open Stdlib_upstream_compatible

let print_results name results =
  print_endline (name ^ ": " ^ String.concat " | " results)

(* Each test matches the slices of these lengths, starting at position 1 of
   an array, to check that elements are found relative to the start of the
   slice *)
let lengths = [ 0; 1; 2; 3; 4 ]

(*********************************)
(* Elements of different layouts *)

(* Each test matches slices of length 0, 1 and 3, reading every element *)

(* int *)

let int_slice ~pos ~len (arr : int array) : int slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let int =
  let show = Int.to_string in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| 0; 1; 2; 3; 4 |] in
  let slice len = int_slice ~pos:1 ~len arr in
  print_results "int" (List.map (fun len -> int (slice len)) lengths)

(* string *)

let string_slice ~pos ~len (arr : string array) : string slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let string =
  let show s = s in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| "a"; "b"; "c"; "d"; "e" |] in
  let slice len = string_slice ~pos:1 ~len arr in
  print_results "string" (List.map (fun len -> string (slice len)) lengths)

(* float64 *)

let float64_slice ~pos ~len (arr : float# array) : float# slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let float64 =
  let show = Float_u.to_string in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #0.; #1.; #2.; #3.; #4. |] in
  let slice len = float64_slice ~pos:1 ~len arr in
  print_results "float64" (List.map (fun len -> float64 (slice len)) lengths)

(* float32 *)

let float32_slice ~pos ~len (arr : Float32_u.t array) : Float32_u.t slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let float32 =
  let show = Float32_u.to_string in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #0.s; #1.s; #2.s; #3.s; #4.s |] in
  let slice len = float32_slice ~pos:1 ~len arr in
  print_results "float32" (List.map (fun len -> float32 (slice len)) lengths)

(* bits8 *)

let bits8_slice ~pos ~len (arr : int8# array) : int8# slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let bits8 =
  let show = Int8_u.to_string in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #0s; #1s; #2s; #3s; #4s |] in
  let slice len = bits8_slice ~pos:1 ~len arr in
  print_results "bits8" (List.map (fun len -> bits8 (slice len)) lengths)

(* bits16 *)

let bits16_slice ~pos ~len (arr : int16# array) : int16# slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let bits16 =
  let show = Int16_u.to_string in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #0S; #1S; #2S; #3S; #4S |] in
  let slice len = bits16_slice ~pos:1 ~len arr in
  print_results "bits16" (List.map (fun len -> bits16 (slice len)) lengths)

(* bits32 *)

let bits32_slice ~pos ~len (arr : int32_u array) : int32_u slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let bits32 =
  let show = Int32_u.to_string in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #0l; #1l; #2l; #3l; #4l |] in
  let slice len = bits32_slice ~pos:1 ~len arr in
  print_results "bits32" (List.map (fun len -> bits32 (slice len)) lengths)

(* bits64 *)

let bits64_slice ~pos ~len (arr : int64_u array) : int64_u slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let bits64 =
  let show = Int64_u.to_string in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #0L; #1L; #2L; #3L; #4L |] in
  let slice len = bits64_slice ~pos:1 ~len arr in
  print_results "bits64" (List.map (fun len -> bits64 (slice len)) lengths)

(* word *)

let word_slice ~pos ~len (arr : nativeint_u array) : nativeint_u slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let word =
  let show = Nativeint_u.to_string in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #0n; #1n; #2n; #3n; #4n |] in
  let slice len = word_slice ~pos:1 ~len arr in
  print_results "word" (List.map (fun len -> word (slice len)) lengths)

(* untagged_immediate *)

let untagged_immediate_slice ~pos ~len (arr : int# array) : int# slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let untagged_immediate =
  let show = Int_u.to_string in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #0m; #1m; #2m; #3m; #4m |] in
  let slice len = untagged_immediate_slice ~pos:1 ~len arr in
  print_results "untagged_immediate"
    (List.map (fun len -> untagged_immediate (slice len)) lengths)

(* scannable_product *)

let scannable_product_slice ~pos ~len (arr : #(int * string) array)
    : #(int * string) slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let scannable_product =
  let show #(i, s) = Printf.sprintf "#(%d, %s)" i s in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #(0, "a"); #(1, "b"); #(2, "c"); #(3, "d"); #(4, "e") |] in
  let slice len = scannable_product_slice ~pos:1 ~len arr in
  print_results "scannable_product"
    (List.map (fun len -> scannable_product (slice len)) lengths)

(* nested_scannable_product *)

let nested_scannable_product_slice ~pos ~len
    (arr : #(int * #(string * int)) array) : #(int * #(string * int)) slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let nested_scannable_product =
  let show #(i, #(s, j)) = Printf.sprintf "#(%d, #(%s, %d))" i s j in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr =
    [| #(0, #("a", 5)); #(1, #("b", 6)); #(2, #("c", 7)); #(3, #("d", 8));
       #(4, #("e", 9)) |]
  in
  let slice len = nested_scannable_product_slice ~pos:1 ~len arr in
  print_results "nested_scannable_product"
    (List.map (fun len -> nested_scannable_product (slice len)) lengths)

(* ignorable_product *)

let ignorable_product_slice ~pos ~len (arr : #(float# * int8#) array)
    : #(float# * int8#) slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let ignorable_product =
  let show #(f, i) =
    Printf.sprintf "#(%s, %s)" (Float_u.to_string f) (Int8_u.to_string i)
  in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr =
    [| #(#0., #5s); #(#1., #6s); #(#2., #7s); #(#3., #8s); #(#4., #9s) |]
  in
  let slice len = ignorable_product_slice ~pos:1 ~len arr in
  print_results "ignorable_product"
    (List.map (fun len -> ignorable_product (slice len)) lengths)

(* ignorable_product_with_int *)

let ignorable_product_with_int_slice ~pos ~len (arr : #(int * int64_u) array)
    : #(int * int64_u) slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array pos))
    ~len:(Nativeint_u.of_int len)

let ignorable_product_with_int =
  let show #(i, j) = Printf.sprintf "#(%d, %s)" i (Int64_u.to_string j) in
  function
  | [&| |] -> "empty"
  | [&| a |] -> show a
  | [&| a; b; c |] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [| #(0, #5L); #(1, #6L); #(2, #7L); #(3, #8L); #(4, #9L) |] in
  let slice len = ignorable_product_with_int_slice ~pos:1 ~len arr in
  print_results "ignorable_product_with_int"
    (List.map (fun len -> ignorable_product_with_int (slice len)) lengths)

(********************)
(* Immutable slices *)

(* The same tests, for a layout of values and an unboxed layout *)

(* int *)

let int_imm_slice ~pos ~len (arr : int iarray) : int slice_imm =
  Slice_imm.unsafe_of_ptr
    (Ptr_imm.of_idx arr (Idx_imm.unsafe_create_into_iarray pos))
    ~len:(Nativeint_u.of_int len)

let int_imm =
  let show = Int.to_string in
  function
  | [&: :] -> "empty"
  | [&: a :] -> show a
  | [&: a; b; c :] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [: 0; 1; 2; 3; 4 :] in
  let slice len = int_imm_slice ~pos:1 ~len arr in
  print_results "int_imm" (List.map (fun len -> int_imm (slice len)) lengths)

(* float64 *)

let float64_imm_slice ~pos ~len (arr : float# iarray) : float# slice_imm =
  Slice_imm.unsafe_of_ptr
    (Ptr_imm.of_idx arr (Idx_imm.unsafe_create_into_iarray pos))
    ~len:(Nativeint_u.of_int len)

let float64_imm =
  let show = Float_u.to_string in
  function
  | [&: :] -> "empty"
  | [&: a :] -> show a
  | [&: a; b; c :] -> String.concat " " [ show a; show b; show c ]
  | _ -> "other"

let () =
  let arr = [: #0.; #1.; #2.; #3.; #4. :] in
  let slice len = float64_imm_slice ~pos:1 ~len arr in
  print_results "float64_imm"
    (List.map (fun len -> float64_imm (slice len)) lengths)

(**********)
(* Shapes *)

(* Matching many lengths *)
let length = function
  | [&| |] -> "0"
  | [&| _ |] -> "1"
  | [&| _; _ |] -> "2"
  | [&| _; _; _ |] -> "3"
  | [&| _; _; _; _ |] -> "4"
  | _ -> "other"

let () =
  List.iter
    (fun a -> print_endline (length (Slice.of_array a)))
    [ [||]; [| 0 |]; [| 0; 1 |]; [| 0; 1; 2 |]; [| 0; 1; 2; 3 |];
      [| 0; 1; 2; 3; 4 |] ]

(* Elements at any position discriminate between rows of the same length *)
let classify = function
  | [&| 0; _; _ |] -> "starts with 0"
  | [&| _; _; 0 |] -> "ends with 0"
  | [&| _; _; _ |] -> "three"
  | [&| 0 |] -> "just 0"
  | _ -> "other"

let () =
  List.iter
    (fun a -> print_endline (classify (Slice.of_array a)))
    [ [| 0; 1; 2 |]; [| 1; 2; 0 |]; [| 1; 2; 3 |]; [| 0 |]; [| 1 |] ]

(* Or-patterns of different lengths *)
let last_of_one_or_two = function
  | [&| x |] | [&| _; x |] -> string_of_int x
  | _ -> "other"

let () =
  List.iter
    (fun a -> print_endline (last_of_one_or_two (Slice.of_array a)))
    [ [| 1 |]; [| 1; 2 |]; [| 1; 2; 3 |] ]

(* Slices in several columns *)
let columns s t =
  match #(s, t) with
  | #([&| x |], [&| |]) -> Printf.sprintf "%d, empty" x
  | #([&| |], [&| y; _ |]) -> Printf.sprintf "empty, %d" y
  | #(_, _) -> "other"

let () =
  print_endline (columns (Slice.of_array [| 1 |]) (Slice.of_array [||]));
  print_endline (columns (Slice.of_array [||]) (Slice.of_array [| 2; 3 |]));
  print_endline (columns (Slice.of_array [| 1 |]) (Slice.of_array [| 2 |]))

(* A slice of a length that no case matches raises [Match_failure] *)
let[@warning "-8"] only_one = function [&| x |] -> x

let () =
  match only_one (Slice.of_array [| 1; 2 |]) with
  | x -> Printf.printf "%d\n" x
  | exception Match_failure _ -> print_endline "Match_failure"

(* The type of a slice can be abbreviated *)
type 'a abbrev = 'a slice

let first_of_abbrev (s : int abbrev) =
  match s with [&| x; _ |] -> string_of_int x | _ -> "other"

let () = print_endline (first_of_abbrev (Slice.of_array [| 1; 2 |]))

(********************)
(* Mutable elements *)

(* As for mutable record fields, an element is read once, before the guard,
   and later rows use the value read then *)
let read_before_guard arr =
  match Slice.of_array arr with
  | [&| _ |] when (arr.(0) <- 2; false) -> -1
  | [&| x |] -> x
  | _ -> 0

let () = Printf.printf "%d\n" (read_before_guard [| 1 |])

(************************)
(* Dereference patterns *)

external get : ('a : any mod separable). 'a array -> int -> 'a
  = "%array_safe_get"
[@@layout_poly]

(* Dereference patterns bind the addresses of elements... *)
let set_second arr =
  match int_slice ~pos:1 ~len:3 arr with
  | [&| _; deref_ a; _ |] -> Addr.set a 20
  | _ -> ()

let () =
  let arr = [| 0; 1; 2; 3; 4 |] in
  set_second arr;
  Array.iter (Printf.printf "%d ") arr;
  print_newline ()

(* ...and of parts of unboxed elements *)
let set_second_string arr =
  match scannable_product_slice ~pos:1 ~len:3 arr with
  | [&| _; #(_, deref_ a); _ |] -> Addr.set a "x"
  | _ -> ()

let () =
  let arr = [| #(0, "a"); #(1, "b"); #(2, "c"); #(3, "d"); #(4, "e") |] in
  set_second_string arr;
  for i = 0 to 4 do
    let #(n, s) = get arr i in
    Printf.printf "#(%d, %s) " n s
  done;
  print_newline ()

(****************)
(* Empty slices *)

(* The pointer of an empty slice is never used, so it can be invalid *)
let first_or_empty = function
  | [&| |] -> "empty"
  | [&| x; _ |] -> string_of_int x
  | _ -> "other"

external unsafe_slice_of_parts :
  ('b : value_or_null) 'a. #(#('b * int64_u) * nativeint_u) -> 'a slice
  = "%identity"

let () =
  print_endline
    (first_or_empty (unsafe_slice_of_parts #(#(Null, #0L), #0n)))

(****************************************)
(* Rests: elements of different layouts *)

external array_length : ('a : any mod separable). 'a array -> int
  = "%array_length"
[@@layout_poly]

external iarray_length : ('a : any mod separable). 'a iarray -> int
  = "%array_length"
[@@layout_poly]

let float_slice arr = float64_slice ~pos:0 ~len:(array_length arr) arr
let int32_slice arr = bits32_slice ~pos:0 ~len:(array_length arr) arr
let int8_slice arr = bits8_slice ~pos:0 ~len:(array_length arr) arr
let int16_slice arr = bits16_slice ~pos:0 ~len:(array_length arr) arr

let mixed_slice arr =
  ignorable_product_with_int_slice ~pos:0 ~len:(array_length arr) arr

let float_slice_imm arr =
  float64_imm_slice ~pos:0 ~len:(iarray_length arr) arr

let pair_slice (arr : #(int * int) array) : #(int * int) slice =
  Slice.unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array 0))
    ~len:(Nativeint_u.of_int (array_length arr))

(* Elements that are pointers *)

let rec concat = function
  | [&| |] -> ""
  | [&| s; .. as r |] -> s ^ concat r

let () = print_endline (concat (Slice.of_array [| "ab"; "cd"; "ef" |]))

(* Unboxed elements, of different sizes *)

let rec sum_float = function
  | [&| |] -> #0.0
  | [&| x; .. as r |] -> Float_u.add x (sum_float r)

let () =
  Printf.printf "%.1f\n"
    (Float_u.to_float (sum_float (float_slice [| #1.5; #2.5; #3.0 |])))

let rec sum_int32 = function
  | [&| |] -> #0l
  | [&| x; .. as r |] -> Int32_u.add x (sum_int32 r)

let () =
  Printf.printf "%ld\n"
    (Int32_u.to_int32 (sum_int32 (int32_slice [| #1l; #2l; #3l; #4l |])))

let rec sum_int8 = function
  | [&| |] -> 0
  | [&| x; .. as r |] -> Int8_u.to_int x + sum_int8 r

let () =
  Printf.printf "%d\n"
    (sum_int8 (int8_slice [| #1s; #2s; #3s; #4s; #5s |]))

let rec sum_pairs = function
  | [&| |] -> 0
  | [&| #(x, y); .. as r |] -> x + y + sum_pairs r

let () =
  Printf.printf "%d\n"
    (sum_pairs (pair_slice [| #(1, 10); #(2, 20); #(3, 30) |]))

let rec sum_int16 = function
  | [&| |] -> 0
  | [&| x; .. as r |] -> Int16_u.to_int x + sum_int16 r

let () = Printf.printf "%d\n" (sum_int16 (int16_slice [| #1S; #2S; #300S |]))

let rec sum_mixed = function
  | [&| |] -> 0L
  | [&| #(i, j); .. as r |] ->
      Int64.add (Int64.of_int i) (Int64.add (Int64_u.to_int64 j) (sum_mixed r))

let () =
  Printf.printf "%Ld\n"
    (sum_mixed (mixed_slice [| #(1, #10L); #(2, #20L) |]))

(* Suffixes of unboxed elements of different sizes *)

let last_float = function
  | [&| ..; x |] -> Float_u.to_float x
  | [&| |] -> 0.

let () =
  Printf.printf "%.1f\n" (last_float (float_slice [| #1.5; #2.5; #3.5 |]))

let last_two_int8 = function
  | [&| ..; x; y |] -> Int8_u.to_int x + Int8_u.to_int y
  | _ -> -1

let () =
  Printf.printf "%d\n" (last_two_int8 (int8_slice [| #1s; #2s; #30s; #40s |]))

(***************************)
(* Rests: immutable slices *)

let rec sum_imm = function
  | [&: :] -> 0
  | [&: x; .. as r :] -> x + sum_imm r

let () = Printf.printf "%d\n" (sum_imm (Slice_imm.of_iarray [: 1; 2; 3; 4 :]))

let last_imm = function
  | [&: ..; x :] -> x
  | [&: :] -> 0

let () = Printf.printf "%d\n" (last_imm (Slice_imm.of_iarray [: 1; 2; 3 :]))

let rec sum_float_imm = function
  | [&: :] -> 0.
  | [&: x; .. as r :] -> Float_u.to_float x +. sum_float_imm r

let () =
  Printf.printf "%.1f\n" (sum_float_imm (float_slice_imm [: #0.5; #1.5 :]))

(*****************)
(* Rests: shapes *)

(* Lengths and shapes *)

let rec length = function
  | [&| |] -> 0
  | [&| _; .. as r |] -> 1 + length r

let describe = function
  | [&| |] -> "empty"
  | [&| x |] -> Printf.sprintf "one: %d" x
  | [&| x; y |] -> Printf.sprintf "two: %d %d" x y
  | [&| x; y; .. as r |] ->
      Printf.sprintf "%d, %d and %d more" x y (length r)

let () =
  List.iter
    (fun a -> print_endline (describe (Slice.of_array a)))
    [ [||]; [| 1 |]; [| 1; 2 |]; [| 1; 2; 3; 4; 5 |] ]

(* Closed and open patterns of different lengths *)

let classify = function
  | [&| 0; .. |] -> "starts with 0"
  | [&| _; _; _ |] -> "three elements"
  | [&| _; .. |] -> "something else"
  | [&| |] -> "empty"

let () =
  List.iter
    (fun a -> print_endline (classify (Slice.of_array a)))
    [ [| 0; 1; 2 |]; [| 1; 2; 3 |]; [| 1; 2 |]; [| 0 |]; [||] ]

(* Elements after the rest *)

let last = function
  | [&| |] -> "none"
  | [&| ..; x |] -> string_of_int x

let () =
  List.iter
    (fun a -> print_endline (last (Slice.of_array a)))
    [ [||]; [| 1 |]; [| 1; 2; 3 |] ]

let ends = function
  | [&| x; .. as r; y |] -> Printf.sprintf "%d..%d, %d between" x y (length r)
  | [&| x |] -> Printf.sprintf "only %d" x
  | [&| |] -> "empty"

let () =
  List.iter
    (fun a -> print_endline (ends (Slice.of_array a)))
    [ [| 1; 2; 3; 4 |]; [| 1; 2 |]; [| 5 |]; [||] ]

(* Prefixes and suffixes of different lengths in one match *)

let mixed = function
  | [&| 0; .. |] -> "starts with 0"
  | [&| ..; 0 |] -> "ends with 0"
  | [&| _; _ |] -> "two"
  | [&| x; ..; y; z |] -> Printf.sprintf "%d %d %d" x y z
  | _ -> "other"

let () =
  List.iter
    (fun a -> print_endline (mixed (Slice.of_array a)))
    [ [| 0; 1 |]; [| 1; 0 |]; [| 1; 2 |]; [| 1; 2; 3 |]; [| 4; 5; 6; 7 |];
      [| 1 |] ]

(* Cases of different shapes that overlap, or are tested together *)

let across = function
  | [&| 0; .. |] -> "starts with 0"
  | [&| 1; _ |] -> "1 and one more"
  | [&| 2; .. |] -> "starts with 2"
  | _ -> "other"

let () =
  List.iter
    (fun a -> print_endline (across (Slice.of_array a)))
    [ [| 0 |]; [| 1; 5 |]; [| 1; 5; 6 |]; [| 2 |]; [| 2; 1 |]; [||] ]

let overlapping b = function
  | [&| 0; .. |] | [&| ..; 0 |] when b -> "0 at an end"
  | [&| _; _ |] -> "two"
  | [&| 1; .. |] | [&| _; 1; .. |] -> "1 in front"
  | _ -> "other"

let () =
  List.iter
    (fun (b, a) -> print_endline (overlapping b (Slice.of_array a)))
    [ (true, [| 0; 1 |]); (false, [| 1; 0 |]); (false, [| 3; 1; 2 |]);
      (true, [| 5; 0 |]); (false, [| 1 |]); (true, [| 2 |]);
      (false, [| 0; 5; 0 |]) ]

(* The rest bound at different positions in an or-pattern *)

let rest_after_marker = function
  | [&| 0; .. as r |] | [&| _; 0; .. as r |] -> length r
  | _ -> -1

let () =
  List.iter
    (fun a -> Printf.printf "%d\n" (rest_after_marker (Slice.of_array a)))
    [ [| 0; 1; 2 |]; [| 1; 0; 2; 3; 4 |]; [| 1; 1 |] ]

(* The rest bound before and after an element in an or-pattern *)

let around_zero = function
  | [&| 0; .. as r |] | [&| .. as r; 0 |] -> length r
  | _ -> -1

let () =
  List.iter
    (fun a -> Printf.printf "%d\n" (around_zero (Slice.of_array a)))
    [ [| 0; 1; 2 |]; [| 1; 2; 3; 0 |]; [| 1; 0; 1 |] ]

(* Groups after groups that match every remaining slice are never tried *)

let[@warning "-11"] after_all g = function
  | [&| .. |] -> "all"
  | [&| _ |] when g () -> "unused"

let[@warning "-11"] after_lengths g = function
  | [&| _; .. |] -> "nonempty"
  | [&| |] -> "empty"
  | [&| _ |] when g () -> "unused"

let () =
  let g () = true in
  print_endline (after_all g (Slice.of_array [| 1 |]));
  print_endline (after_lengths g (Slice.of_array [| 1 |]));
  print_endline (after_lengths g (Slice.of_array [||]))

(***************************)
(* Rests: mutable elements *)

(* As for mutable record fields, an element is read once, before the guard,
   and later rows use the value read then *)

let read_after_guard arr =
  match Slice.of_array arr with
  | [&| _; .. |] when (arr.(0) <- 2; false) -> -1
  | [&| x; .. |] -> x
  | [&| |] -> 0

let () = Printf.printf "%d\n" (read_after_guard [| 1 |])

(* A guard that writes to an element can send a slice to a later group of a
   longer shape, which must still test the length *)

type abc = A | B | C

let mutated_by_guard arr =
  match Slice.of_array arr with
  | [&| C |] -> "C"
  | [&| A; .. |] when (arr.(0) <- C; false) -> "guard"
  | [&| |] -> "empty"
  | [&| B |] -> "B"
  | [&| ..; A |] -> "ends with A"
  | [&| _; x; .. |] ->
      (match x with A -> "A second" | B -> "B second" | C -> "C second")

let () =
  print_endline
    (try mutated_by_guard [| A |] with Match_failure _ -> "Match_failure")

let mutated_by_guard_closed arr =
  match Slice.of_array arr with
  | [&| C |] -> "C"
  | [&| A; .. |] when (arr.(0) <- C; false) -> "guard"
  | [&| B |] -> "B"
  | [&| ..; A |] -> "ends with A"
  | [&| _; _; _; .. |] -> "long"
  | [&| |] -> "empty"
  | [&| _; x |] ->
      (match x with A -> "A second" | B -> "B second" | C -> "C second")

let () =
  print_endline
    (try mutated_by_guard_closed [| A |]
     with Match_failure _ -> "Match_failure")

(*******************************)
(* Rests: dereference patterns *)

(* Dereference patterns on elements *)

let second_addr = function
  | [&| _; deref_ a; .. |] -> Some a
  | _ -> None

let () =
  let arr = [| 1; 2; 3 |] in
  match second_addr (Slice.of_array arr) with
  | Some a ->
      Addr.set a 20;
      Printf.printf "%d %d\n" (Addr.get a) arr.(1)
  | None -> print_endline "no second element"

(* Dereference patterns on elements after the rest *)

let () =
  let arr = [| 1; 2; 3 |] in
  match Slice.of_array arr with
  | [&| ..; deref_ a |] ->
      Addr.set a 30;
      Printf.printf "%d %d\n" (Addr.get a) arr.(2)
  | [&| |] -> print_endline "empty"

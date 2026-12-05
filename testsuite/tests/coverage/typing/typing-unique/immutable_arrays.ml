(* TEST
  oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unique/immutable_arrays.ml, an expect test. *)

(* The elements of an immutable array are tracked separately, but matching on
   the array aliases it, and so all of its elements. *)

let unique_use (_x @ unique) = ()
[%%expect.type {|
val unique_use : 'a @ unique -> unit
|}]


let f (x @ unique) =
  match x with [: a; b :] -> unique_use a; unique_use b | _ -> ()
[%%expect.error {|
File "_", line 1, characters 54-55:
Error: This value is used here as unique,
       but it is part of a value that has already been used in an array pattern at:
File "_", line 1, characters 15-25:
  
|}]


let f x = match x with [: a; b :] -> (a, b, a) | _ -> assert false
[%%expect.type {|
val f : ('a : value_maybe_null). 'a iarray -> 'a * 'a * 'a
|}]


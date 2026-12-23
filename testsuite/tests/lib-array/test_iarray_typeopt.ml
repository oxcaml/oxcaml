(* TEST
   include stdlib_stable;
   flags = "-dlambda -dcanonical-ids";
   expect;
*)

module Array = Stdlib.Array
open Stdlib_stable.IarrayLabels

[%%expect {|
0
module Array = Array
0
|}]

(* See test_iarray_typeopt-no-flat-float-array.ml for tests of [: [: :] :] that depend on
   the flat float array optimization. *)

(* Test that reading from an iarray generates an immutable load (iarray.get) *)

let arr = [: "a"; "b"; "c" :];;
[%%expect {|
(let (arr/0 =[value<array<addr>>] (makearray_imm[addr] "a" "b" "c"))
  (apply (field_imm 1 (global Toploop!)) "arr" arr/0))
val arr : string iarray = [:"a"; "b"; "c":]
|}];;

let _ = arr.:(1);;
[%%expect {|
(let (arr/0 =? (apply (field_imm 0 (global Toploop!)) "arr"))
  (iarray.get[addr indexed by int] arr/0 1))
- : string = "b"
|}]

let _ = get arr 1;;
[%%expect {|
(let (arr/0 =? (apply (field_imm 0 (global Toploop!)) "arr"))
  (iarray.get[addr indexed by int] arr/0 1))
- : string = "b"
|}]

let _ = unsafe_get arr 1;;
[%%expect {|
(let (arr/0 =? (apply (field_imm 0 (global Toploop!)) "arr"))
  (iarray.unsafe_get[addr indexed by int] arr/0 1))
- : string = "b"
|}]

type 'a alias = 'a iarray
let arr : string alias = [: "a"; "b"; "c" :];;
[%%expect {|
0
type 'a alias = 'a iarray
(let (arr/1 =[value<array<addr>>] (makearray_imm[addr] "a" "b" "c"))
  (apply (field_imm 1 (global Toploop!)) "arr" arr/1))
val arr : string alias = [:"a"; "b"; "c":]
|}];;

let _ = arr.:(1);;
[%%expect {|
(let (arr/1 =? (apply (field_imm 0 (global Toploop!)) "arr"))
  (iarray.get[addr indexed by int] arr/1 1))
- : string = "b"
|}]

let _ = get arr 1;;
[%%expect {|
(let (arr/1 =? (apply (field_imm 0 (global Toploop!)) "arr"))
  (iarray.get[addr indexed by int] arr/1 1))
- : string = "b"
|}]

let _ = unsafe_get arr 1;;
[%%expect {|
(let (arr/1 =? (apply (field_imm 0 (global Toploop!)) "arr"))
  (iarray.unsafe_get[addr indexed by int] arr/1 1))
- : string = "b"
|}]

let mut_arr = [| "a"; "b"; "c" |];;
let arr = of_array mut_arr;;
[%%expect {|
(let (mut_arr/0 =[value<array<addr>>] (makearray[addr] "a" "b" "c"))
  (apply (field_imm 1 (global Toploop!)) "mut_arr" mut_arr/0))
val mut_arr : string array = [|"a"; "b"; "c"|]
(let
  (mut_arr/0 =? (apply (field_imm 0 (global Toploop!)) "mut_arr")
   arr/2 =[value<array<addr>>]
     (apply (field_imm 13 (global Stdlib_stable__IarrayLabels!)) mut_arr/0))
  (apply (field_imm 1 (global Toploop!)) "arr" arr/2))
val arr : string iarray = [:"a"; "b"; "c":]
|}];;

let _ = arr.:(1);;
[%%expect {|
(let (arr/2 =? (apply (field_imm 0 (global Toploop!)) "arr"))
  (iarray.get[addr indexed by int] arr/2 1))
- : string = "b"
|}]

let _ = get arr 1;;
[%%expect {|
(let (arr/2 =? (apply (field_imm 0 (global Toploop!)) "arr"))
  (iarray.get[addr indexed by int] arr/2 1))
- : string = "b"
|}]

let _ = unsafe_get arr 1;;
[%%expect {|
(let (arr/2 =? (apply (field_imm 0 (global Toploop!)) "arr"))
  (iarray.unsafe_get[addr indexed by int] arr/2 1))
- : string = "b"
|}]

(* And check that arrays are still mutable loads (array.get) *)

let mut_arr = [| "a"; "b"; "c" |];;
[%%expect {|
(let (mut_arr/1 =[value<array<addr>>] (makearray[addr] "a" "b" "c"))
  (apply (field_imm 1 (global Toploop!)) "mut_arr" mut_arr/1))
val mut_arr : string array = [|"a"; "b"; "c"|]
|}]

let _ = mut_arr.(1);;
[%%expect {|
(let (mut_arr/1 =? (apply (field_imm 0 (global Toploop!)) "mut_arr"))
  (array.get[addr indexed by int] mut_arr/1 1))
- : string = "b"
|}]

let _ = Array.get mut_arr 1;;
[%%expect {|
(let (mut_arr/1 =? (apply (field_imm 0 (global Toploop!)) "mut_arr"))
  (array.get[addr indexed by int] mut_arr/1 1))
- : string = "b"
|}]

let _ = Array.unsafe_get mut_arr 1;;
[%%expect {|
(let (mut_arr/1 =? (apply (field_imm 0 (global Toploop!)) "mut_arr"))
  (array.unsafe_get[addr indexed by int] mut_arr/1 1))
- : string = "b"
|}]

type 'a alias = 'a array
let mut_arr : string alias = [| "a"; "b"; "c" |];;
[%%expect {|
0
type 'a alias = 'a array
(let (mut_arr/2 =[value<array<addr>>] (makearray[addr] "a" "b" "c"))
  (apply (field_imm 1 (global Toploop!)) "mut_arr" mut_arr/2))
val mut_arr : string alias = [|"a"; "b"; "c"|]
|}];;

let _ = mut_arr.(1);;
[%%expect {|
(let (mut_arr/2 =? (apply (field_imm 0 (global Toploop!)) "mut_arr"))
  (array.get[addr indexed by int] mut_arr/2 1))
- : string = "b"
|}]

let _ = Array.get mut_arr 1;;
[%%expect {|
(let (mut_arr/2 =? (apply (field_imm 0 (global Toploop!)) "mut_arr"))
  (array.get[addr indexed by int] mut_arr/2 1))
- : string = "b"
|}]

let _ = Array.unsafe_get mut_arr 1;;
[%%expect {|
(let (mut_arr/2 =? (apply (field_imm 0 (global Toploop!)) "mut_arr"))
  (array.unsafe_get[addr indexed by int] mut_arr/2 1))
- : string = "b"
|}]

let arr = [: "a"; "b"; "c" :];;
let mut_arr = to_array arr;;
[%%expect {|
(let (arr/3 =[value<array<addr>>] (makearray_imm[addr] "a" "b" "c"))
  (apply (field_imm 1 (global Toploop!)) "arr" arr/3))
val arr : string iarray = [:"a"; "b"; "c":]
(let
  (arr/3 =? (apply (field_imm 0 (global Toploop!)) "arr")
   mut_arr/3 =[value<array<addr>>]
     (apply (field_imm 12 (global Stdlib_stable__IarrayLabels!)) arr/3))
  (apply (field_imm 1 (global Toploop!)) "mut_arr" mut_arr/3))
val mut_arr : string array = [|"a"; "b"; "c"|]
|}];;

let _ = mut_arr.(1);;
[%%expect {|
(let (mut_arr/3 =? (apply (field_imm 0 (global Toploop!)) "mut_arr"))
  (array.get[addr indexed by int] mut_arr/3 1))
- : string = "b"
|}]

let _ = Array.get mut_arr 1;;
[%%expect {|
(let (mut_arr/3 =? (apply (field_imm 0 (global Toploop!)) "mut_arr"))
  (array.get[addr indexed by int] mut_arr/3 1))
- : string = "b"
|}]

let _ = Array.unsafe_get mut_arr 1;;
[%%expect {|
(let (mut_arr/3 =? (apply (field_imm 0 (global Toploop!)) "mut_arr"))
  (array.unsafe_get[addr indexed by int] mut_arr/3 1))
- : string = "b"
|}]

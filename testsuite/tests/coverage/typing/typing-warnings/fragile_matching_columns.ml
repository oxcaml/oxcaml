(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/fragile_matching_columns.ml, an expect test. *)

[@@@warning "+4"]

(* A match is fragile for a type if it would stay exhaustive when
   constructors are added to the type, i.e. if it has wildcards where values
   of the type are matched. *)

type a = A1 | A2
[%%expect.type {|
type a = A1 | A2
|}]
type b = B1 | B2
[%%expect.type {|
type b = B1 | B2
|}]


(* Fragile for both types. *)
let f = function (A1, _) -> 0 | (_, B1) -> 1 | (_, _) -> 2
[%%expect.type {|
val f : a * b -> int
|}]


(* Not fragile: all the constructors of both types are listed. *)
let f = function (A1, _) -> 0 | (_, B1) -> 1 | (A2, B2) -> 2
[%%expect.type {|
val f : a * b -> int
|}]


(* Constructors inside arrays count. *)
let f = function [| A1 |] -> 0 | _ -> 1
[%%expect.type {|
val f : a array -> int
|}]


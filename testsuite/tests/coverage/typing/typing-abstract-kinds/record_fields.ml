(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds/record_fields.ml, an expect test. *)

(* The fields of records can have abstract kinds. *)
kind_ k
type t : k
[%%expect.type {|
type t : k
|}]


type r = { x : t; y : int }
[%%expect.type {|
type r = { x : t; y : int; }
|}]


type u = #{ x : t; y : int }
[%%expect.type {|
type u = #{ x : t; y : int; }
|}]


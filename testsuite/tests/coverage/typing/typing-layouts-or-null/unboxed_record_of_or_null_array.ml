(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-or-null/unboxed_record_of_or_null_array.ml, an expect test. *)

(* An array of a single-field unboxed record of an [or_null] type holds the
   field's values, including [Null]. *)
type t = #{ x : string or_null }
[%%expect.type {|
type t = #{ x : string or_null; }
|}]

let show (#{ x } : t) = match x with Null -> "Null" | This s -> s
[%%expect.type {|
val show : t -> string
|}]

let s =
  let a = [| #{ x = Null }; #{ x = This "a" } |] in
  show a.(0) ^ " " ^ show a.(1)
[%%expect.type {|
val s : string
|}]


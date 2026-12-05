(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recordarg/inline_record_row_parameter.ml, an expect test. *)

(* The type of an inline record is parameterised by the open variant types
   of its fields, as by type variables, so that it is instantiated with the
   type it is in. *)
type 'a t = A of { f : 'a } constraint 'a = [> `X ]
[%%expect.type {|
type 'a t = A of { f : 'a; } constraint 'a = [> `X ]
|}]
let f (A r) = r.f
[%%expect.type {|
val f : ([> `X ] as 'a) t -> 'a
|}]
let g (A r) = A r
[%%expect.type {|
val g : ([> `X ] as 'a) t -> 'a t
|}]


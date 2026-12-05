(* TEST
   flags += " -w -53";
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/unboxed_gadt_mode_bound_representation.ml, an expect test. *)

(* The payload of an unboxed GADT constructor whose existential has a mode
   bound is represented by the payload type under that bound. When the
   payload is an abbreviation ([float id]), finding the representation
   expands it to [float] under the bound, which must be transparent: an
   array of [float t] is a flat float array (tag 254, [Obj.double_array_tag]),
   as an array of [float] is. *)
type 'a id = 'a
[%%expect.type {|
type 'a id = 'a
|}]
type 'a t = A : ('b : value mod portable). 'b id -> 'b t [@@unboxed]
[%%expect.type {|
type 'a t = A : ('b : value mod portable). 'b id -> 'b t [@@unboxed]
|}]
let tag =
  let a : float t array = [| A 1.0 |] in
  Obj.tag (Obj.repr a) = Obj.double_array_tag
[%%expect.type {|
val tag : bool
|}]


(* Checking the layout of [float# u] looks through [u] to its payload,
   [float#] under the mode bound, which has layout [float64] whatever its
   modes: it is not a value. *)
type ('a : any) u = A : ('b : any mod portable). 'b -> 'b u [@@unboxed]
[%%expect.type {|
type ('a : any) u = A : ('b : any mod portable). 'b -> 'b u [@@unboxed]
|}]
type ('a : value) requires_value
[%%expect.type {|
type 'a requires_value
|}]
type float_u = float# u requires_value
[%%expect.error {|
File "_", line 1, characters 15-23:
Error: This type float# u should be an instance of type ('a : value)
       The layout of float# u is float64
         because of the definition of u at file "<phrase_3>", line 1, characters 0-71.
       But the layout of float# u must be a value layout
         because of the definition of requires_value at file "<phrase_4>", line 1, characters 0-32.
|}]


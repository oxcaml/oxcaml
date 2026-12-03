(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-sigsubst/type_function_variants.ml, an expect test. *)

(* Substituting a type constructor by a type function whose body is a
   polymorphic variant instantiates the variant at each use. *)

module type S1 = sig type 'a t val x : int t val y : bool t end
  with type 'a t := [`A of 'a | `B]
[%%expect.type {|
module type S1 =
  sig val x : [ `A of int | `B ] val y : [ `A of bool | `B ] end
|}]


(* A variant shared in the body is shared in each instance. *)
module type S2 = sig type 'a t val x : int t end
  with type 'a t := ([`A of 'a] as 'v) * 'v
[%%expect.type {|
module type S2 = sig val x : [ `A of int ] * [ `A of int ] end
|}]


module type S3 = sig type 'a t val x : int t end
  with type 'a t := < m : [`A of 'a] >
[%%expect.type {|
module type S3 = sig val x : < m : [ `A of int ] > end
|}]


module type S4 = sig type 'a t val x : (int t -> int t) end
  with type 'a t := [`A of 'a | `C of [`D]]
[%%expect.type {|
module type S4 =
  sig
    val x : [ `A of int | `C of [ `D ] ] -> [ `A of int | `C of [ `D ] ]
  end
|}]


(* The row variable of an open variant under a polymorphic method is
   instantiated too. *)
module type S5 = sig type 'a t val x : int t end
  with type 'a t := < m : 'r. ([> `A of 'a] as 'r) -> unit >
[%%expect.type {|
module type S5 = sig val x : < m : 'a. ([> `A of int ] as 'a) -> unit > end
|}]


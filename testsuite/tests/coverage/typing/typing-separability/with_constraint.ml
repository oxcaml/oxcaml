(* TEST
 flat-float-array;
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-separability/with_constraint.ml, an expect test. *)

(* A [with] constraint can make the existential variable of an unboxed
   constructor in the signature non-separable. *)
module type S = sig
  type ('a : value mod external_) s : value mod external_
  type t = A : ('a : value mod external_). 'a s -> t [@@unboxed]
end
[%%expect.type {|
module type S =
  sig
    type ('a : value mod external_) s : value mod external_
    type t = A : ('a : value mod external_). 'a s -> t [@@unboxed]
  end
|}]
type ('a : value mod external_) u = U of 'a [@@unboxed]
[%%expect.type {|
type ('a : value mod external_) u = U of 'a [@@unboxed]
|}]


module type T = S with type ('a : value mod external_) s = 'a u and type t = int
[%%expect.error {|
File "_", line 1, characters 68-80:
Error: This type cannot be unboxed because
       it might contain both float and non-float values,
       depending on the instantiation of the existential variable 'a.
       You should annotate it with [@@ocaml.boxed].
|}]


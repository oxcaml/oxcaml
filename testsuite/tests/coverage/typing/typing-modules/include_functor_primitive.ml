(* TEST
 oxpect;
*)

(* Ported from a sample of Leo White (AI)'s tests that kill the mutants of
   typing/: oxcaml/tests/typing/typedtree/typedtree_samples.ml. Including
   a functor applied to a structure with a primitive coerces the primitive to
   a value. *)

module type S = sig val f : int -> int end
module F (X : S) = struct let g = X.f end
module M = struct
  external f : int -> int = "%identity"
  include functor F
end
[%%expect.type {|
module M : sig external f : int -> int = "%identity" val g : int -> int end
|}]

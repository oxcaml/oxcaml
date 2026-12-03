(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/runtime_component_mismatch_explanations.ml, an expect test. *)

(* First-class modules can only be coerced without changing their runtime
   representation. Here [f] is a primitive in [S1], which has no runtime
   position, but a value in [S2]: [M] is at position 1 in [S2], which [S1]
   doesn't have, and the explanation can only say that the positions
   differ. *)
module type S1 = sig external f : int -> int = "%identity" module M : sig end end
[%%expect.type {|
module type S1 =
  sig external f : int -> int = "%identity" module M : sig end end
|}]
module type S2 = sig val f : int -> int module M : sig end end
[%%expect.type {|
module type S2 = sig val f : int -> int module M : sig end end
|}]
let g (m : (module S1)) = (m :> (module S2))
[%%expect.error {|
File "_", line 1, characters 26-44:
Error: Type (module S1) is not a subtype of (module S2)
       The two packages types do not share the same positions for runtime
       components.
|}]


(* CR-someday: the components of [M] are permuted, but the explanation can't
   say which: it looks for the signature of [M] in the environment outside
   [P1], where the module type [T] is unknown. *)
module type P1 = sig
  module type T = sig val x : int val y : int end
  module M : T
end
[%%expect.type {|
module type P1 =
  sig module type T = sig val x : int val y : int end module M : T end
|}]
module type P2 = sig
  module type T = sig val x : int val y : int end
  module M : sig val y : int val x : int end
end
[%%expect.type {|
module type P2 =
  sig
    module type T = sig val x : int val y : int end
    module M : sig val y : int val x : int end
  end
|}]
let g (m : (module P1)) = (m :> (module P2))
[%%expect.error {|
File "_", line 1, characters 26-44:
Error: Type (module P1) is not a subtype of (module P2)
       The two packages types do not share the same positions for runtime
       components.
|}]


(* CR-someday: similarly for an equality of module types. *)
module X : sig
  module type S = sig
    module type T = sig val x : int val y : int end
    module M : sig val y : int val x : int end
  end
end = struct
  module type S = sig
    module type T = sig val x : int val y : int end
    module M : T
  end
end
[%%expect.error {|
File "_", lines 5-10, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module type S =
             sig
               module type T = sig val x : int val y : int end
               module M : T
             end
         end
       is not included in
         sig
           module type S =
             sig
               module type T = sig val x : int val y : int end
               module M : sig val y : int val x : int end
             end
         end
       Module type declarations do not match:
         module type S =
           sig
             module type T = sig val x : int val y : int end
             module M : T
           end
       does not match
         module type S =
           sig
             module type T = sig val x : int val y : int end
             module M : sig val y : int val x : int end
           end
       At position module type S = <here>
       Illegal permutation of runtime components in a module type.
|}]


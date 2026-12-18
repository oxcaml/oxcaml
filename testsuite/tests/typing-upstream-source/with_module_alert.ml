(* TEST
 expect;
*)

(* Outside the universe [upstream], [with module] checks the inclusion once,
   so it reports an alert once. *)

module Deprecated : sig
  val x : int [@@deprecated "use y"]
  val z : string
end = struct
  let x = 1
  let z = ""
end
module type Has_a = sig module A : sig val x : int val z : int end end
module type T = Has_a with module A = Deprecated
[%%expect{|
module Deprecated : sig val x : int val z : string end
module type Has_a = sig module A : sig val x : int val z : int end end
Line 9, characters 16-48:
9 | module type T = Has_a with module A = Deprecated
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert deprecated: x
use y
Line 2, characters 2-36:
2 |   val x : int [@@deprecated "use y"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 8, characters 39-50:
8 | module type Has_a = sig module A : sig val x : int val z : int end end
                                           ^^^^^^^^^^^
  Expected signature

Line 9, characters 16-48:
9 | module type T = Has_a with module A = Deprecated
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this "with" constraint, the new definition of "A"
       does not match its original definition in the constrained signature:
       Modules do not match:
         sig val x : int val z : string end
       is not included in
         sig val x : int val z : int end
       Values do not match: val z : string is not included in val z : int
       The type "string" is not compatible with the type "int"
|}]

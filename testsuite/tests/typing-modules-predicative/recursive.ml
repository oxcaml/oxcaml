(* TEST
 expect;
*)

module type L = sig module type V end
[%%expect{|
module type L = sig module type V end
|}]

(* Instantiation in the signature of a recursive module. *)
module rec C : sig
  module I : sig module type X end with module type X = L
end = C
and D : sig end = D
[%%expect{|
Line 2, characters 13-57:
2 |   module I : sig module type X end with module type X = L
                 ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this "with" constraint, the new definition of "X"
       does not match its original definition in the constrained signature:
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "V".
|}]

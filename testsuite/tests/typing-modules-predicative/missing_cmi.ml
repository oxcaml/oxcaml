(* TEST
 flags = "-no-alias-deps -w -49";
 expect;
*)

(* The type of an alias to a unit whose .cmi is missing is unknown, so a
   module type containing the alias may be large. *)
module type T = sig module X = Missing_unit end
module I : sig module type U end = struct module type U = T end
[%%expect{|
module type T = sig module X = Missing_unit end
Line 2, characters 35-63:
2 | module I : sig module type U end = struct module type U = T end
                                       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig module type U = T end
       is not included in
         sig module type U end
       Module type declarations do not match:
         module type U = T
       does not match
         module type U
       An abstract module type can only be instantiated by a small module
       type, but this module type may be large because the definition of
       "Missing_unit" is not available.
|}]

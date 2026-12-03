(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/alias_in_functor_parameter_to_missing_module.ml, an expect test. *)

(* An alias in a parameter of an expected functor may refer to a module of
   the expected signature that the actual signature lacks. Comparing the
   parameters then meets an alias whose target is not in the environment,
   which is not an error of its own: only the missing module is reported. *)
module M : sig
  module C : sig end
  module F : functor (X : sig module B = C end) -> sig end
end = struct
  module F (X : sig module B : sig end end) = struct end
end
[%%expect.error {|
File "_", lines 3-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module F : functor (X : sig module B : sig end end) -> sig end
         end
       is not included in
         sig
           module C : sig end
           module F : functor (X : sig module B = C end) -> sig end
         end
       The module C is required but not provided
       File "<phrase_0>", line 1, characters 2-20: Expected declaration
|}]


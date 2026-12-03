(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/abbreviate_in_error_messages.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module Width = struct
  module type S1 = sig
    val a : int
    val b : int
    val c : int
    val d : int
    val e : int
  end


  module type F = functor
    (X :
      sig
        module M1 : sig include S1 end
        module M2 : sig include S1 end
        module M3 : sig include S1 end
        module M4 : sig include S1 end
        module M5 : sig include S1 end
        module M6 : sig include S1 end
        module M7 : sig include S1 end
      end
    ) -> S1

  module G(F:F)(X:functor() -> S1) = F(X)
end
[%%expect.error {|
File "_", line 23, characters 37-41:
Error: Modules do not match: functor () -> S1 is not included in
       sig
         module M1 :
           sig
             val a : int
             val b : int
             val c : int
             val d : int
             val e : int
           end
         module M2 :
           sig val a : int val b : int val c : int val d : int ... end
         module M3 : sig ... end
         module M4 : sig ... end
         module M5 : sig ... end
         module M6 : sig ... end
         module M7 : sig ... end
       end
     This module should not be a functor, a structure was expected.
     Moreover, the type of the functor body is incompatible with the expected
     module type.
|}]




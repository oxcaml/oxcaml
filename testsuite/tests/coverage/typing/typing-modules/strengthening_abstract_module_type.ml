(* TEST
 flags = "-extension module_strengthening";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/strengthening_abstract_module_type.ml, an expect test. *)

(* Module types strengthened with a module, where the module type is
   abstract, so the strengthening can't be expanded. *)

(* Applying a functor to a structure removes the strengthening with the
   argument's modules, and keeps the one with the other modules. *)
module G (Y : sig module type T module M : T end) = struct
  module F (X : sig module M : Y.T end) = struct
    module N = (X.M : Y.T with X.M)
    module P = (Y.M : Y.T with Y.M)
  end
  module A = F (struct module M = Y.M end)
end
[%%expect.type {|
module G :
  functor (Y : sig module type T module M : T end) ->
    sig
      module F :
        functor (X : sig module M : Y.T end) ->
          sig module N : (Y.T with X.M) module P : (Y.T with Y.M) end
      module A : sig module N : Y.T module P : (Y.T with Y.M) end
    end
|}]


(* The module type may declare abstract module types, which strengthening
   with a functor argument leaves abstract: a generative functor returning
   it can't be applied in the body of an applicative functor. *)
module F (Y : sig module type T module M : T end) = struct
  module G () = struct module N = (Y.M : Y.T with Y.M) end
  module H = G ()
end
[%%expect.error {|
File "_", line 2, characters 13-17:
Error: This expression creates fresh types.
       It is not allowed inside applicative functors.
|}]


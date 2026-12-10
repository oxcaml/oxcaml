(* TEST
 ocamlrunparam += ",l=32k";
 ocamlc_byte_exit_status = "2";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Instantiating an abstract module type with the signature that declares
   it makes signature inclusion loop.
   Andreas Rossberg's encoding (caml-list, July 1999) of Harper and
   Lillibridge's example (POPL 1994). The small stack limit turns the loop
   into a stack overflow. *)

module type I = sig
  module type A
  module F :
    functor (X : sig module type A = A module F : functor (X : A) -> sig end end)
      -> sig end
end

module type J = sig
  module type A = I
  module F : functor (X : I) -> sig end
end

module Loop (X : J) = (X : I)

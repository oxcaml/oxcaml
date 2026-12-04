(* TEST
 oxpect;
*)

(* From testsuite/tests/shapes/shape_size_blowup.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, converted to
   oxpect. *)

module type S0 = sig
  type key
  type value

  type z1
  type z2
  type z3
  type z4
  type z5

  type z6
  type z7
  type z8
  type z9
  type z10
end

module M0 = struct
  type key
  type value

  type z1
  type z2
  type z3
  type z4
  type z5

  type z6
  type z7
  type z8
  type z9
  type z10
end

module type S0' = sig
  include S0
  type additional
end

(* note: our terms M{n} use a coercion from S0' to S0,
   which avoids the 'identity coercion' fast path in includemod;
   removing the 'additional' field from S0' above makes the
   -dshape output smaller (from exponential to constant). *)
module type S1 = (S0 -> S0') -> S0
module M1 : S1 = functor (P1 : S0 -> S0') -> P1(M0)

module type S2 = (S1 -> S0') -> S0
module M2 : S2 = functor (P1 : S1 -> S0') -> P1(M1)

(*
 * OCaml's `forall` is implemented such that, unusually,
 * (forall a. P a \/ Q a) <=> (forall a. P a) \/ (forall b. Q b).
 *)

module M (X : sig
  type 'a t
  val x : ('a t, 'a t) Either.t
end) : sig
  val y : ('a X.t, 'b X.t) Either.t
end

module M (X : sig
  type 'a t
  val x : ('a t, 'a t) Either.t
end) : sig
  val y : ('a X.t, 'b X.t) Either.t
end

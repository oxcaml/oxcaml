module M (X : sig
  type 'a t
  val x : ('a t, 'a t) Either.t
end) : sig
  val y : ('a X.t, 'b X.t) Either.t
end = struct
  let y =
    match X.x with
    | Either.Left x -> Either.Left x
    | Either.Right x -> Either.Right x
end

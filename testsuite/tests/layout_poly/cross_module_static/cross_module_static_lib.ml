let poly_ id x = x

let poly_ pair x y = #(x, y)

let calls = ref 0

let poly_ counted_id x =
  incr calls;
  x

module Stamper = functor[@inline never] (X : sig @@ dynamic
  val offset : int
  val counter : int ref
end @ static) -> struct
  let () = incr calls
  let initial = !X.counter
  let[@inline never] poly_ with_stamp x =
    incr X.counter;
    #(X.offset + !X.counter, counted_id x)
end

module type Id_y = sig
  val id : layout_ l. ('a : l). 'a -> 'a
  val y : int @@ dynamic
end

module type Sum_result = sig
  val i : int @@ dynamic
  val f : layout_ l. ('a : l). 'a -> 'a
end

module Sum (M : Id_y @ static) (N : Id_y @ static) = struct
  let i = M.id (N.id ((10 * M.y) + N.y))
  let poly_ f x = M.id (N.id x)
end

module (Sum_one @ static) = Sum (struct
  let poly_ id x = x
  let y = 1
end)

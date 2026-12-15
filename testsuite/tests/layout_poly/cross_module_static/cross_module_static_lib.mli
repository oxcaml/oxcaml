@@ static

val id : layout_ l. ('a : l). 'a -> 'a

val pair : layout_ l1 l2. ('a : l1) ('b : l2). 'a -> 'b -> #('a * 'b)

val calls : int ref @@ dynamic

val counted_id : layout_ l. ('a : l). 'a -> 'a

module Stamper (X : sig
  val offset : int @@ dynamic
  val counter : int ref @@ dynamic
end @ static) : sig
  val initial : int @@ dynamic
  val with_stamp : layout_ l. ('a : l). 'a -> #(int * 'a)
end @ static

module type Id_y = sig
  val id : layout_ l. ('a : l). 'a -> 'a
  val y : int @@ dynamic
end

module type Sum_result = sig
  val i : int @@ dynamic
  val f : layout_ l. ('a : l). 'a -> 'a
end

module Sum (M : Id_y @ static) (N : Id_y @ static) : Sum_result @ static

module Sum_one (N : Id_y @ static) : Sum_result @ static

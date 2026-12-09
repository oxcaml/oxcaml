type t

val of_int : int -> t

val to_int : t -> int

val add : t -> t -> t

val add3 : t -> t -> t -> t

external id : 'a -> 'a = "%identity"

val apply2 : ('a -> 'b -> 'c) -> 'a -> 'b -> 'c

val fold : ('acc -> 'a -> 'acc) -> 'acc -> 'a list -> 'acc

val pair : 'a -> 'b -> 'a * 'b

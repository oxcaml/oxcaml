type t
val create : int -> t option
val get : t -> int
law_? get_is_even (e : t) : get e mod 2 = 0

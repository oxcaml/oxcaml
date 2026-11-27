type t
val create : int -> t option
val get : t -> int
law_? get_is_even (e : t) : get e mod 2 = 0
law_? create_even (i : int) : i mod 2 = 0 implies_ (get (Option.get (create i))) = i
law_? create_odd (i : int) : i mod 2 = 1 implies_ Option.is_none (create i)

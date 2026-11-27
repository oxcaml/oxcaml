type t = int
let get i = i
law_? get_is_even (e : t) : get e mod 2 = 0
let create i = if i mod 2 = 0 then Some i else None
law_? create_even (i : int) : i mod 2 = 0 implies_ (get (Option.get (create i))) = i
law_? create_odd (i : int) : i mod 2 = 1 implies_ Option.is_none (create i)

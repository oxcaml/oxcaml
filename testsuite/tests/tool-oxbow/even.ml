type t = int
let get i = i
law_? get_is_even (e : t) : get e mod 2 = 0
let create i = if i mod 2 = 0 then Some i else None

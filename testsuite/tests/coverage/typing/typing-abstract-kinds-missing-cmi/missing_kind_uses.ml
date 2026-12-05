external id : ('a : Missing_kind_defs.k_any). 'a -> 'a = "%identity"
[@@layout_poly]

let pair : ('a : Missing_kind_defs.k_val). 'a -> #('a * int) =
  fun x -> #(x, 0)

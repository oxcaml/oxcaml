let poly_ id x = x
let poly_ apply f x = f x
let local () =
  let poly_ id' x = x in
  id' 42
let poly_ f = fun x ->
  let y = (x, 1) in
  y

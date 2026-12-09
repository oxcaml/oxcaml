type t = int

let of_int n = n

let to_int n = n

let[@inline never] add x y = x + y

let[@inline never] add3 x y z = x + y + z

external id : 'a -> 'a = "%identity"

let[@inline never] apply2 f x y = f x y

let[@inline never] rec fold f acc = function
  | [] -> acc
  | x :: xs -> fold f (f acc x) xs

let[@inline never] pair x y = x, y

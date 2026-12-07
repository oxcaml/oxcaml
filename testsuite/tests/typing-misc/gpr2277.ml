(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let f (type t) (x : t) = x

[%%expect.type {|
val f : 't -> 't
|}]

let g (type t') (x : t') = x

let g' (x : ' t') = x

[%%expect.type {|
val g : ' t' -> ' t'
val g' : ' t' -> ' t'
|}]

let h (type a'bc) (x : a'bc) = x

let h' (x : ' a'bc) = x

[%%expect.type {|
val h : ' a'bc -> ' a'bc
val h' : ' a'bc -> ' a'bc
|}]

let i (type fst snd) (x : fst) (y : snd) = (x, y)

[%%expect.type {|
val i : 'fst -> 'snd -> 'fst * 'snd
|}]

let j (type fst snd fst' snd') (x : fst) (y : snd) (a : fst') (b : snd') =
  ((x, y), (a, b))

[%%expect.type {|
val j : 'fst -> 'snd -> 'fst' -> 'snd' -> ('fst * 'snd) * ('fst' * 'snd')
|}]

(* Variable names starting with _ are reserved for the compiler. *)
let k (type _weak1) (x : _weak1) = x

[%%expect.type {|
val k : 'a -> 'a
|}]

let l (type _') (x : _') = x

[%%expect.type {|
val l : 'a -> 'a
|}]

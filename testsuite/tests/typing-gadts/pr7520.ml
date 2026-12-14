(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ('a, 'b) eq = Refl : ('a, 'a) eq
type empty = (int, string) eq

let f = function `Foo (_ : empty) -> .
[%%expect{|
val f : [< `Foo of empty ] -> 'a
|}]

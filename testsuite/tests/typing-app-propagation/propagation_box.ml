(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* [box] stub *)
open (struct
  let box x = Obj.magic Obj.magic x
end : sig
  val box : ('a : float64). 'a -> 'a box
end)
[%%expect.type {|
|}]

type t = A | B
type s = A | B

let pair x y = (box x, y)
[%%expect.error {|
Line 4, characters 16-19:
4 | let pair x y = (box x, y)
                    ^^^
Error: Unbound value "box"
|}]
[%%expect.type {|
type t = A | B
type s = A | B
|}]

let p () : float * t = pair #1.0 A
[%%expect.error {|
Line 1, characters 23-27:
1 | let p () : float * t = pair #1.0 A
                           ^^^^
Error: Unbound value "pair"
|}]
[%%expect.type {|
|}]

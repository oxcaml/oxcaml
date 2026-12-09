(* TEST
 oxpect;
*)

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
File "_", line 1, characters 16-19:
Error: Unbound value box
|}]
[%%expect.type {|
|}]

let p () : float * t = pair #1.0 A
[%%expect.error {|
File "_", line 1, characters 23-27:
Error: Unbound value pair
|}]
[%%expect.type {|
|}]

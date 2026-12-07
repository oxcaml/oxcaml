(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* [box] stub *)
open (struct
  let box x = Obj.magic Obj.magic x
end : sig
  val box : ('a : float64). 'a -> 'a box
end)
[%%expect.type {|
val box : ('a : float64). 'a -> 'a box
|}]

type t = A | B
type s = A | B

let pair x y = (box x, y)
[%%expect.type {|
type t = A | B
type s = A | B
val pair : ('a : float64) 'b. 'a -> 'b -> 'a box * 'b
|}]

let p () : float * t = pair #1.0 A
[%%expect.principal {|
Line 1, characters 23-34:
1 | let p () : float * t = pair #1.0 A
                           ^^^^^^^^^^^
Error: This expression has type "float * s"
       but an expression was expected of type "float * t"
       Type "s" is not compatible with type "t"
|}]
[%%expect.type {|
val p : unit -> float * t
|}]

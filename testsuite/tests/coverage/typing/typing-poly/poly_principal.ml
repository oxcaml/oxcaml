(* TEST
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-poly/poly.ml (expect test), with -principal, as
   the expect tool also runs it: the items of it that reach code that no other
   test in stage 1 reaches, converted to oxpect. *)

;;
;;

class virtual ['a] olist = object
  method virtual fold : 'c. f:('a -> 'c -> 'c) -> init:'c -> 'c
end
[%%expect.type {|
class virtual ['a] olist :
  object method virtual fold : f:('a -> 'c -> 'c) -> init:'c -> 'c end
|}]
;;
;;

class ['a] ostream1 ~hd ~tl = object (self : 'b)
  inherit ['a] olist
  val hd = hd
  val tl : 'b = tl
  method hd = hd
  method tl = tl
  method fold ~f ~init =
    self#tl#fold ~f ~init:(f self#hd init)
end
[%%expect.warn {|
File "_", line 7, characters 4-16:
Warning 18 [not-principal]: this use of a polymorphic method is not
  principal.
|}]
[%%expect.type {|
class ['a] ostream1 :
  hd:'a ->
  tl:'b ->
  object ('b)
    val hd : 'a
    val tl : 'b
    method fold : f:('a -> 'c -> 'c) -> init:'c -> 'c
    method hd : 'a
    method tl : 'b
  end
|}]
;;

v#m `A
[%%expect.error {|
File "_", line 1, characters 0-1:
Error: Unbound value v
|}];;
;;

class point ~x ~y = object
  val x : int = x
  val y : int = y
  method x = x
  method y = y
end
[%%expect.type {|
class point :
  x:int ->
  y:int -> object val x : int val y : int method x : int method y : int end
|}]
;;
;;

class color_point ~x ~y ~color = object
  inherit point ~x ~y
  val color : string = color
  method color = color
end
[%%expect.type {|
class color_point :
  x:int ->
  y:int ->
  color:string ->
  object
    val color : string
    val x : int
    val y : int
    method color : string
    method x : int
    method y : int
  end
|}]
;;
;;

class circle (p : #point) ~r = object
  val p = (p :> point)
  val r = r
  method virtual distance : 'a. (#point as 'a) -> float
  method distance p' =
    let dx = p#x - p'#x and dy = p#y - p'#y in
    let d = sqrt (float (dx * dx + dy * dy)) -. float r in
    if d < 0. then 0. else d
end
[%%expect.type {|
class circle :
  #point ->
  r:int ->
  object val p : point val r : int method distance : #point -> float end
|}]
;;
;;

let p0 = new point ~x:3 ~y:5
[%%expect.type {|
val p0 : point
|}]
let c = new circle p0 ~r:2
[%%expect.type {|
val c : circle
|}]
;;
;;

fun x -> (x : < m : 'a. 'a * 'b > as 'b)#m;;
fun x -> (x : < m : 'a. 'b * 'a list> as 'b)#m;;
let f x = (x : < m : 'a. 'b * (< n : 'a; .. > as 'a) > as 'b)#m
[%%expect.type {|
val f :
  (< m : 'b. 'a * (< n : 'b; .. > as 'b) > as 'a) ->
  (< m : 'd. 'c * (< n : 'd; .. > as 'd) > as 'c) * (< n : 'e; .. > as 'e)
|}]
;;

(* PR#5560 *)

let (a, b) = (raise Exit : int * int)
[%%expect.output {|
Fatal error: exception Stdlib.Exit
[Process exit 2]
|}]
[%%expect.type {|
val a : int
val b : int
|}]

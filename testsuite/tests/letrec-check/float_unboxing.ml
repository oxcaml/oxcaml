(* TEST
 oxpect;
*)

(* This program is a minimal example which segfault if
   (e1.x <- e2) considers that (e2) is in Return mode,
   rather than Dereference -- here a write to a
   field in a statically-known all-float record is
   unboxed on the flight, so accepting this example
   would dereference (when running `g.f <- y` with y
   uninitialized) an arbitrary address. *)
type t = { mutable f: float }
let g = { f = 0.0 }
let rec x = (g.f <- y; ()) and y = 2.0;;
[%%expect.error {|
File "_", line 1, characters 12-26:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

(* same example, with object instance variables
   instead of record fields *)
class c = object
  val mutable f = 0.0
  method m =
    let rec x = (f <- y; ()) and y = 2.0 in f
end
[%%expect.error {|
File "_", line 3, characters 16-28:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.warn {|
File "_", line 3, characters 12-13:
Warning 26 [unused-var]: unused variable x.
File "_", line 3, characters 33-34:
Warning 26 [unused-var]: unused variable y.
|}];;
let _ = print_float (new c)#m;;
[%%expect.error {|
File "_", line 1, characters 25-26:
Error: Unbound class c
|}]
[%%expect.type {|
|}];;

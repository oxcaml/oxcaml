(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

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
Line 3, characters 12-26:
3 | let rec x = (g.f <- y; ()) and y = 2.0;;
                ^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
type t = { mutable f : float; }
val g : t
|}];;

(* same example, with object instance variables
   instead of record fields *)
class c = object
  val mutable f = 0.0
  method m =
    let rec x = (f <- y; ()) and y = 2.0 in f
end;;
let _ = print_float (new c)#m;;
[%%expect.error {|
Line 4, characters 16-28:
4 |     let rec x = (f <- y; ()) and y = 2.0 in f
                    ^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"

Line 6, characters 25-26:
6 | let _ = print_float (new c)#m;;
                             ^
Error: Unbound class "c"
|}]
[%%expect.warn {|
Line 4, characters 12-13:
4 |     let rec x = (f <- y; ()) and y = 2.0 in f
                ^
Warning 26 [unused-var]: unused variable "x".

Line 4, characters 33-34:
4 |     let rec x = (f <- y; ()) and y = 2.0 in f
                                     ^
Warning 26 [unused-var]: unused variable "y".
|}]
[%%expect.type {|
|}];;

(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

#syntax quotations on

(* Test that having another [eval]-named type in scope is sane. *)

(* Predefined [eval] reduces as expected *)
let x : <[int]> eval = 42
[%%expect.type {|
val x : int
|}]

(* Define another type named [eval] *)
let f_predef (x : 'a eval) = x
type 'a predef_eval = 'a eval
type 'a eval
let f_override (x : 'a eval) = x
[%%expect.type {|
val f_predef : 'a eval -> 'a eval
type 'a predef_eval = 'a eval
type 'a eval
val f_override : 'a eval -> 'a eval
|}]

(* Type names are distinguished sensibly *)
let f_predef_and_override = f_predef, f_override
[%%expect.type {|
val f_predef_and_override :
  ('a eval/2 -> 'a eval/2) * ('b eval/1 -> 'b eval/1)
|}]

(* [predef_eval] still reduces *)
let f (x : <[int]> predef_eval) : int = x
[%%expect.type {|
val f : <[int]> predef_eval -> int
|}]
(* ...but the fake [eval] does not *)
let f (x : <[int]> eval) : int = x
[%%expect.error {|
Line 1, characters 33-34:
1 | let f (x : <[int]> eval) : int = x
                                     ^
Error: The value "x" has type "<[int]> eval"
       but an expression was expected of type "int"
|}]
[%%expect.type {|
|}]

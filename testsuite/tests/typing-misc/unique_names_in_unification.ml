(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
type t = A
let x = A
module M = struct
  type t = B
  let f: t -> t = fun B -> x
end;;

[%%expect.error {|
Line 3, characters 27-28:
3 |   let f: t -> t = fun B -> x
                               ^
Error: The value "x" has type "t/2" but an expression was expected of type "t/1"
       Line 2, characters 2-12:
         Definition of type "t/1"
       Line 1, characters 0-10:
         Definition of type "t/2"
|}]
[%%expect.type {|
|}]

module M = struct type t = B end
let y = M.B
module N = struct
  module M = struct
     type t = C
  end
  let f : M.t -> M.t = fun M.C -> y
end;;

[%%expect.error {|
Line 5, characters 34-35:
5 |   let f : M.t -> M.t = fun M.C -> y
                                      ^
Error: The value "y" has type "M/2.t" but an expression was expected of type
         "M/1.t"
       Lines 2-4, characters 2-5:
         Definition of module "M/1"
       Line 1, characters 0-32:
         Definition of module "M/2"
|}]
[%%expect.type {|
|}]

type t = D
[%%expect.error {|
Line 1, characters 0-10:
1 | type t = D
    ^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/1".
Line 1, characters 0-10:
1 | type t = A
    ^^^^^^^^^^
  Type "t/2" came from this include.
Line 1, characters 4-5:
1 | let x = A
        ^
  The value "x" has no valid type if "t/2" is shadowed.
|}]
let f: t -> t = fun D -> x;;


[%%expect.error {|
Line 1, characters 25-26:
1 | let f: t -> t = fun D -> x;;
                             ^
Error: The value "x" has type "t/2" but an expression was expected of type "t/1"
       Line 1, characters 0-10:
         Definition of type "t/1"
       Line 1, characters 0-10:
         Definition of type "t/2"
|}]
[%%expect.type {|
|}]

type ttt
type ttt = A of ttt | B of uuu
and uuu  = C of uuu | D of ttt;;
[%%expect.type {|
|}]

type nonrec ttt = X of ttt
let x: ttt = let rec y = A y in y;;
[%%expect.error {|
Line 1, characters 32-33:
1 | let x: ttt = let rec y = A y in y;;
                                    ^
Error: The value "y" has type "ttt/2" but an expression was expected of type
         "ttt/1"
       Line 1, characters 0-26:
         Definition of type "ttt/1"
       Line 1, characters 0-30:
         Definition of type "ttt/2"
|}]
[%%expect.type {|
|}]

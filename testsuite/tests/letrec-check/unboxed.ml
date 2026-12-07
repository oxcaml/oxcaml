(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
(* CR layouts: Using layout annotations here is not backward-compatible.
   We can delete this when internal ticket 1110 is resolved.
*)

type r = R of r list [@@unboxed]
let rec a = R [a];;
[%%expect.type {|
|}];;


type t = {x: int64} [@@unboxed]
let rec x = {x = y} and y = 3L;;
[%%expect.error {|
Line 2, characters 12-19:
2 | let rec x = {x = y} and y = 3L;;
                ^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
|}];;

(* This test was made to error by disallowing singleton recursive unboxed types.
   We keep it in case these are re-allowed, in which case it should error with:
   [This kind of expression is not allowed as right-hand side of "let rec"] *)
type r = A of r [@@unboxed]
let rec y = A y;;
[%%expect.error {|
Line 1, characters 0-27:
1 | type r = A of r [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The definition of "r" is recursive without boxing:
         "r" contains "r"

Line 2, characters 12-13:
2 | let rec y = A y;;
                ^
Error: Unbound constructor "A"
|}]
[%%expect.type {|
|}];;

(* This test is not allowed if 'a' is unboxed, but should be accepted
   as written *)
type a = {a: b}
and b = X of a | Y

let rec a =
  {a=
    (if Sys.opaque_identity true then
       X a
     else
       Y)};;
[%%expect.type {|
|}];;

type a = {a: b }[@@unboxed]
and b = X of a | Y

let rec a =
  {a=
    (if Sys.opaque_identity true then
       X a
     else
       Y)};;
[%%expect.error {|
Lines 5-9, characters 2-10:
5 | ..{a=
6 |     (if Sys.opaque_identity true then
7 |        X a
8 |      else
9 |        Y)}..
Error: This kind of expression is not allowed as right-hand side of "let rec"

Lines 1-2, characters 0-18:
1 | type a = {a: b }[@@unboxed]
2 | and b = X of a | Y
Error: Illegal shadowing of included type "a/2" by "a/1".
Lines 1-2, characters 0-18:
1 | type a = {a: b}
2 | and b = X of a | Y
  Type "a/2" came from this include.
Line 4, characters 8-9:
4 | let rec a =
            ^
  The value "a" has no valid type if "a/2" is shadowed.
|}]
[%%expect.type {|
|}];;

(* This test is not allowed if 'c' is unboxed, but should be accepted
   as written *)
type d = D of e
and e = V of d | W;;
[%%expect.type {|
|}];;

let rec d =
  D
    (if Sys.opaque_identity true then
       V d
     else
       W);;
[%%expect.type {|
|}];;

type d = D of e [@@unboxed]
and e = V of d | W;;

let rec d =
  D
    (if Sys.opaque_identity true then
       V d
     else
       W);;
[%%expect.error {|
Lines 5-9, characters 2-9:
5 | ..D
6 |     (if Sys.opaque_identity true then
7 |        V d
8 |      else
9 |        W)..
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
|}];;

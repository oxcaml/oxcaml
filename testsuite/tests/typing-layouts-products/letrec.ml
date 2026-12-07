(* TEST
 flambda2;
 include stdlib_upstream_compatible;
 {
   oxpect;
 }
*)
[@@@oxpect.stop_after "lambda"]

(* This test was made to error by disallowing singleton recursive unboxed types.
   We keep it in case these are re-allowed, in which case it should error with:
   [This kind of expression is not allowed as right-hand side of "let rec"] *)
type t : value = #{ t : t }
[%%expect.error {|
Line 1, characters 0-27:
1 | type t : value = #{ t : t }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The definition of "t" is recursive without boxing:
         "t" contains "t"
|}]
let rec t = #{ t = t }
[%%expect.error {|
Line 1, characters 15-16:
1 | let rec t = #{ t = t }
                   ^
Error: Unbound unboxed record field "t"
|}]
[%%expect.type {|
|}]


type t : value = { u : t }
let rec t = #{ u = t }
[%%expect.error {|
Line 1, characters 12-22:
1 | let rec t = #{ u = t }
                ^^^^^^^^^^
Error: This expression has type "t#" but an expression was expected of type "t"
|}]
[%%expect.type {|
|}]

type bx = { bx : ubx }
and ubx = #{ ubx : bx }
[%%expect.type {|
|}]

let rec t = #{ ubx = { bx = t } }
[%%expect.type {|
|}]

let rec t = { bx = #{ ubx = t } }
[%%expect.type {|
|}]

type bx = { bx : bx2# }
and bx2 = { bx2 : bx }
[%%expect.type {|
|}]

let rec t = #{ bx2 = { bx = t } }
[%%expect.type {|
|}]

let rec t = { bx = #{ bx2 = t } }
[%%expect.type {|
|}]

(* The cycle-finding algorithm in genprintval does not store non-values in its
   [ObjTbl.t]. As a result, a cyclic unboxed record may be printed twice
   ([unboxed_cycle] in this example), but any cycle will contain at least one
   boxed value and will eventually be detected by genprintval. *)
type unboxed = #{ b : boxed option; name : string }
and boxed = { mutable a : unboxed }

let unboxed_cycle =
  let t = { a = #{ b = None; name = "t" } } in
  t.a <- #{ b = Some t; name = "t" };
  t.a
[%%expect.type {|
|}]

(* The below is adapted from [testsuite/tests/letrec-check/unboxed.ml]. *)

type t = #{x: int64}
let rec x = #{x = y} and y = 3L;;
[%%expect.error {|
Line 1, characters 12-20:
1 | let rec x = #{x = y} and y = 3L;;
                ^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
|}];;

type t = {x: int64}
let rec x = #{x = y} and y = 3L;;
[%%expect.error {|
Line 1, characters 12-20:
1 | let rec x = #{x = y} and y = 3L;;
                ^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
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

type a = #{ a: b }
and b = X of a | Y
[%%expect.error {|
Lines 1-2, characters 0-18:
1 | type a = #{ a: b }
2 | and b = X of a | Y
Error: Illegal shadowing of included type "a/2" by "a/3".
Lines 1-2, characters 0-18:
1 | type a = {a: b}
2 | and b = X of a | Y
  Type "a/2" came from this include.
Line 1, characters 8-9:
1 | let rec a =
            ^
  The value "a" has no valid type if "a/2" is shadowed.
|}]

let rec a =
  #{a=
    (if Sys.opaque_identity true then
       X a
     else
       Y)};;
[%%expect.error {|
Lines 2-6, characters 2-10:
2 | ..#{a=
3 |     (if Sys.opaque_identity true then
4 |        X a
5 |      else
6 |        Y)}..
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
|}];;

type a = { a: b }
and b = X of a# | Y

let rec a =
  #{a=
    (if Sys.opaque_identity true then
       X a
     else
       Y)};;
[%%expect.error {|
Lines 2-6, characters 2-10:
2 | ..#{a=
3 |     (if Sys.opaque_identity true then
4 |        X a
5 |      else
6 |        Y)}..
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
|}];;

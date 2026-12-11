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
let rec t = #{ t = t }
[%%expect.error {|
Line 1, characters 0-27:
1 | type t : value = #{ t : t }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The definition of "t" is recursive without boxing:
         "t" contains "t"

Line 2, characters 15-16:
2 | let rec t = #{ t = t }
                   ^
Error: Unbound unboxed record field "t"
|}]
[%%expect.type {|
|}]


type t : value = { u : t }
let rec t = #{ u = t }
[%%expect.error {|
Line 2, characters 12-22:
2 | let rec t = #{ u = t }
                ^^^^^^^^^^
Error: This expression has type "t#" but an expression was expected of type "t"
|}]
[%%expect.type {|
type t = { u : t; }
|}]

type bx = { bx : ubx }
and ubx = #{ ubx : bx }
[%%expect.type {|
type bx = { bx : ubx; }
and ubx = #{ ubx : bx; }
|}]

let rec t = #{ ubx = { bx = t } }
[%%expect.type {|
val t : ubx
|}]

let rec t = { bx = #{ ubx = t } }
[%%expect.type {|
val t : bx
|}]

type bx = { bx : bx2# }
and bx2 = { bx2 : bx }
[%%expect.type {|
type bx = { bx : bx2#; }
and bx2 = { bx2 : bx; }
|}]

let rec t = #{ bx2 = { bx = t } }
[%%expect.type {|
val t : bx2#
|}]

let rec t = { bx = #{ bx2 = t } }
[%%expect.type {|
val t : bx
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
type unboxed = #{ b : boxed option; name : string; }
and boxed = { mutable a : unboxed; }
val unboxed_cycle : unboxed
|}]

(* The below is adapted from [testsuite/tests/letrec-check/unboxed.ml]. *)

type t = #{x: int64}
let rec x = #{x = y} and y = 3L;;
[%%expect.error {|
Line 2, characters 12-20:
2 | let rec x = #{x = y} and y = 3L;;
                ^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
type t = #{ x : int64; }
|}];;

type t = {x: int64}
let rec x = #{x = y} and y = 3L;;
[%%expect.error {|
Line 2, characters 12-20:
2 | let rec x = #{x = y} and y = 3L;;
                ^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
type t = { x : int64; }
|}];;

(* This test is not allowed if 'a' is unboxed, but should be accepted
   as written *)
type a' = {a: b}
and b = X of a' | Y

let rec a =
  {a=
    (if Sys.opaque_identity true then
       X a
     else
       Y)};;
[%%expect.type {|
type a' = { a : b; }
and b = X of a' | Y
val a : a'
|}];;

type a = #{ a: b }
and b = X of a | Y

let rec a =
  #{a=
    (if Sys.opaque_identity true then
       X a
     else
       Y)};;
[%%expect.error {|
Lines 5-9, characters 2-10:
5 | ..#{a=
6 |     (if Sys.opaque_identity true then
7 |        X a
8 |      else
9 |        Y)}..
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
type a = #{ a : b; }
and b = X of a | Y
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
Lines 5-9, characters 2-10:
5 | ..#{a=
6 |     (if Sys.opaque_identity true then
7 |        X a
8 |      else
9 |        Y)}..
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
type a = { a : b; }
and b = X of a# | Y
|}];;

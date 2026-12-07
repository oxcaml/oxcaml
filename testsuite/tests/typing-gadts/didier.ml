(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type 'a ty =
  | Int : int ty
  | Bool : bool ty

let fbool (type t) (x : t) (tag : t ty) =
  match tag with
  | Bool -> x
;;
[%%expect.warn {|
Lines 8-9, characters 2-13:
8 | ..match tag with
9 |   | Bool -> x
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Int"
|}]
[%%expect.type {|
type 'a ty = Int : int ty | Bool : bool ty
val fbool : 't -> 't ty -> 't
|}];;
(* val fbool : 'a -> 'a ty -> 'a = <fun> *)
(** OK: the return value is x of type t **)

let fint (type t) (x : t) (tag : t ty) =
  match tag with
  | Int -> x > 0
;;
[%%expect.warn {|
Lines 2-3, characters 2-16:
2 | ..match tag with
3 |   | Int -> x > 0
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Bool"
|}]
[%%expect.type {|
val fint : 't -> 't ty -> bool
|}];;
(* val fint : 'a -> 'a ty -> bool = <fun> *)
(** OK: the return value is x > 0 of type bool;
This has used the equation t = bool, not visible in the return type **)

(* not principal *)
let f (type t) (x : t) (tag : t ty) =
  match tag with
  | Int -> x > 0
  | Bool -> x
;;
[%%expect.principal {|
Line 4, characters 12-13:
4 |   | Bool -> x
                ^
Error: The value "x" has type "t" = "bool" but an expression was expected of type
         "bool"
       This instance of "bool" is ambiguous:
       it would escape the scope of its equation
|}]
[%%expect.type {|
val f : 't -> 't ty -> bool
|}];;
(* val f : 'a -> 'a ty -> bool = <fun> *)

(* fail for both *)
let g (type t) (x : t) (tag : t ty) =
  match tag with
  | Bool -> x
  | Int -> x > 0
;;
[%%expect.error {|
Line 4, characters 11-16:
4 |   | Int -> x > 0
               ^^^^^
Error: This expression has type "bool" but an expression was expected of type
         "t" = "int"
|}]
[%%expect.principal {|
Line 4, characters 11-16:
4 |   | Int -> x > 0
               ^^^^^
Error: This expression has type "bool" but an expression was expected of type
         "t" = "int"
       This instance of "int" is ambiguous:
       it would escape the scope of its equation
|}];;
(* Error: This expression has type bool but an expression was expected of type
t = int *)

(* OK *)
let g (type t) (x : t) (tag : t ty) : bool =
  match tag with
  | Bool -> x
  | Int -> x > 0
;;
[%%expect.type {|
val g : 't -> 't ty -> bool
|}];;

let id x = x;;
let idb1 = (fun id -> let _ = id true in id) id;;
let idb2 : bool -> bool = id;;
let idb3 ( _ : bool ) = false;;

let g (type t) (x : t) (tag : t ty) =
  match tag with
  | Bool -> idb3 x
  | Int -> x > 0
;;
[%%expect.type {|
val id : 'a -> 'a
val idb1 : bool -> bool
val idb2 : bool -> bool
val idb3 : bool -> bool
val g : 't -> 't ty -> bool
|}];;

let g (type t) (x : t) (tag : t ty) =
  match tag with
  | Bool -> idb2 x
  | Int -> x > 0
;;
[%%expect.type {|
val g : 't -> 't ty -> bool
|}];;

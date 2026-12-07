(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module M = struct type t = A | B end;;;;

type 'a t = I : int t | M : M.t t;;;;

type dyn = Sigma : 'a t * 'a -> dyn;;;;

let f = function Sigma (M, A) -> ();;
[%%expect.warn {|
Line 9, characters 8-35:
9 | let f = function Sigma (M, A) -> ();;
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Sigma (M, B)"
|}];;

type _ t = IntLit : int t | BoolLit : bool t;;

(* The following should warn *)

let f (type a) t (x : a) =
  ignore  (t : a t);
  match t, x with
  | IntLit, n -> n+1
  | BoolLit, b -> 1
;;

let f (type a) t (x : a) =
  ignore  (t : a t);
  match t, x with
  | IntLit, n -> n+1
  | _, _ -> 1
;;


let f (type a) t (x : a) =
  begin match t, x with
  | IntLit, n -> n+1
  | BoolLit, b -> 1
  end;
  ignore  (t : a t)
;;
[%%expect.error {|
Line 23, characters 4-11:
23 |   | BoolLit, b -> 1
         ^^^^^^^
Error: This pattern matches values of type "bool t"
       but a pattern was expected which matches values of type "int t"
       Type "bool" is not compatible with type "int"
|}]

let f (type a) t (x : a) =
  begin match t, x with
  | IntLit, n -> n+1
  | _, _ -> 1
  end;
  ignore  (t : a t)
;;
[%%expect.error {|
Line 3, characters 17-18:
3 |   | IntLit, n -> n+1
                     ^
Error: The value "n" has type "a" but an expression was expected of type "int"
|}]

(**********************)
(* Derived from #9019 *)
(**********************)

type _ ab = A | B

module M : sig
  type _ mab
  type _ t = AB : unit ab t | MAB : unit mab t
end = struct
  type 'a mab = 'a ab = A | B
  type _ t = AB : unit ab t | MAB : unit mab t
end;;

open M;;

let f1 t1 =
  match t1 with
  | AB -> true
  | MAB -> false;;
[%%expect.error {|
Line 15, characters 4-6:
15 |   | AB -> true
         ^^
Error: Unbound constructor "AB"
|}]

let f2 (type x) t1 =
  ignore (t1 : x t);
  match t1 with
  | AB -> true
  | MAB -> false;;
[%%expect.error {|
Line 4, characters 4-6:
4 |   | AB -> true
        ^^
Error: This variant pattern is expected to have type "x t"
       There is no constructor "AB" within type "t"
|}]

(* This should warn *)
let f3 t1 =
  ignore (t1 : unit ab t);
  match t1 with
  | AB -> true
  | MAB -> false;;
[%%expect.error {|
Line 4, characters 4-6:
4 |   | AB -> true
        ^^
Error: This variant pattern is expected to have type "unit ab t"
       There is no constructor "AB" within type "t"
|}]

(* Example showing we need to warn when any part of the type is non generic. *)
type (_,_) eq = Refl : ('a,'a) eq;;

let g1 (type x) (e : (x, int option) eq) (x : x) : int option =
   let Refl = e in x;;

(* This should warn *)
let g2 (type x) (e : (x, _ option) eq) (x : x) : int option =
   ignore (e : (x, int option) eq);
   let Refl = e in x;;

(* Issues with "principal level" *)

module Foo : sig
  type t
end = struct
  type t = int
end

type _ gadt = F : Foo.t gadt

type  'a t = { a: 'a; b: 'a gadt } ;;
[%%expect.error {|
Line 21, characters 0-34:
21 | type  'a t = { a: 'a; b: 'a gadt } ;;
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/3".
Line 1, characters 0-44:
1 | type _ t = IntLit : int t | BoolLit : bool t;;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Line 12, characters 4-5:
12 | let f (type a) t (x : a) =
         ^
  The value "f" has no valid type if "t/2" is shadowed.
|}]

let () =
  match [] with
  | [ { a = 3; _ } ; { b = F; _ }] -> ()
  | _ -> ();;

let () =
  match [] with
  | [ { b = F; _ } ; { a = 3; _ }] -> ()
  | _ -> ();;
[%%expect.error {|
Line 8, characters 27-28:
8 |   | [ { b = F; _ } ; { a = 3; _ }] -> ()
                               ^
Error: This pattern matches values of type "int"
       but a pattern was expected which matches values of type "Foo.t"
|}]

type (_, _, _) eq3 = Refl3 : ('a, 'a, 'a) eq3

type  'a t = { a: 'a; b: (int, Foo.t, 'a) eq3 }
;;

let () =
  match [] with
  | [ { a = 3; _ }; { b = Refl3 ; _ }] -> ()
  | _ -> ()
;;

let () =
  match [] with
  | [ { b = Refl3 ; _ }; { a = 3; _ } ] -> ()
  | _ -> ()
;;

(* Unify with 'a first *)

type  'a t = { a: 'a; b: ('a, int, Foo.t) eq3 }
;;

let () =
  match [] with
  | [ { a = 3; _ }; { b = Refl3 ; _ }] -> ()
  | _ -> ()

let () =
  match [] with
  | [ { b = Refl3 ; _ }; { a = 3; _ } ] -> ()
  | _ -> ()


(*************)
(* Some more *)
(*************)

module M : sig type t end = struct type t = int end
module N : sig type t end = struct type t = int end
;;

type 'a foo = { x : 'a; eq : (M.t, N.t, 'a) eq3 };;

let foo x =
  match x with
  | { x = x; eq = Refl3 } -> x
;;

let foo x =
  match x with
  | { x = (x : int); eq = Refl3 } -> x
;;

let foo x =
  match x with
  | { x = (x : N.t); eq = Refl3 } -> x
;;
[%%expect.error {|
Line 56, characters 4-33:
56 |   | { x = (x : N.t); eq = Refl3 } -> x
         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This pattern matches values of type "N.t foo"
       but a pattern was expected which matches values of type "'a"
       This instance of "M.t" is ambiguous:
       it would escape the scope of its equation
|}]

let foo x =
  match x with
  | { x = (x : string); eq = Refl3 } -> x
;;

let bar x =
  match x with
  | { x = x; _ } -> x
;;

let bar x =
  match x with
  | { x = (x : int); _ } -> x
;;

let bar x =
  match x with
  | { x = (x : N.t); _ } -> x
;;

let bar x =
  match x with
  | { x = (x : string); _ } -> x
;;

(* #10822 *)
type t
type u = private t
type ('a, 'b) eq = Refl : ('a, 'a) eq

let foo (type s) x (Refl : (s, u) eq) =
  (x : s :> t)

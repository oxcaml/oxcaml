(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module M = struct type t = A | B end;;
[%%expect.type {|
module M : sig type t = A | B end
|}];;

type 'a t = I : int t | M : M.t t;;
[%%expect.type {|
type 'a t = I : int t | M : M.t t
|}];;

type dyn = Sigma : 'a t * 'a -> dyn;;
[%%expect.type {|
type dyn = Sigma : 'a t * 'a -> dyn
|}];;

let f = function Sigma (M, A) -> ();;
[%%expect.warn {|
Line 1, characters 8-35:
1 | let f = function Sigma (M, A) -> ();;
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Sigma (M, B)"
|}]
[%%expect.type {|
val f : dyn -> unit
|}];;

type _ t = IntLit : int t | BoolLit : bool t;;
[%%expect.type {|
type _ t = IntLit : int t | BoolLit : bool t
|}]

(* The following should warn *)

let f (type a) t (x : a) =
  ignore  (t : a t);
  match t, x with
  | IntLit, n -> n+1
  | BoolLit, b -> 1
;;
[%%expect.type {|
val f : 'a t -> ('a -> int) @ local
|}]

let f (type a) t (x : a) =
  ignore  (t : a t);
  match t, x with
  | IntLit, n -> n+1
  | _, _ -> 1
;;
[%%expect.type {|
val f : 'a t -> 'a -> int
|}]


let f (type a) t (x : a) =
  begin match t, x with
  | IntLit, n -> n+1
  | BoolLit, b -> 1
  end;
  ignore  (t : a t)
;;
[%%expect.error {|
Line 4, characters 4-11:
4 |   | BoolLit, b -> 1
        ^^^^^^^
Error: This pattern matches values of type "bool t"
       but a pattern was expected which matches values of type "int t"
       Type "bool" is not compatible with type "int"
|}]
[%%expect.type {|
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
[%%expect.type {|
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
[%%expect.type {|
type _ ab = A | B
module M : sig type _ mab type _ t = AB : unit ab t | MAB : unit mab t end
|}]

open M;;
[%%expect.type {|
|}]

let f1 t1 =
  match t1 with
  | AB -> true
  | MAB -> false;;
[%%expect.error {|
Line 3, characters 4-6:
3 |   | AB -> true
        ^^
Error: Unbound constructor "AB"
|}]
[%%expect.type {|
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
[%%expect.type {|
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
[%%expect.type {|
|}]

(* Example showing we need to warn when any part of the type is non generic. *)
type (_,_) eq = Refl : ('a,'a) eq;;
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]

let g1 (type x) (e : (x, int option) eq) (x : x) : int option =
   let Refl = e in x;;
[%%expect.type {|
val g1 : ('x, int option) eq -> 'x -> int option
|}]

(* This should warn *)
let g2 (type x) (e : (x, _ option) eq) (x : x) : int option =
   ignore (e : (x, int option) eq);
   let Refl = e in x;;
[%%expect.type {|
val g2 : ('x, int option) eq -> 'x -> int option
|}]

(* Issues with "principal level" *)

module Foo : sig
  type t
end = struct
  type t = int
end

type _ gadt = F : Foo.t gadt

type  'a t' = { a: 'a; b: 'a gadt } ;;
[%%expect.error {|
|}]
[%%expect.type {|
module Foo : sig type t end
type _ gadt = F : Foo.t gadt
type 'a t' = { a : 'a; b : 'a gadt; }
|}]

let () =
  match [] with
  | [ { a = 3; _ } ; { b = F; _ }] -> ()
  | _ -> ();;
[%%expect.type {|
|}]

let () =
  match [] with
  | [ { b = F; _ } ; { a = 3; _ }] -> ()
  | _ -> ();;
[%%expect.error {|
Line 3, characters 27-28:
3 |   | [ { b = F; _ } ; { a = 3; _ }] -> ()
                               ^
Error: This pattern matches values of type "int"
       but a pattern was expected which matches values of type "Foo.t"
|}]
[%%expect.type {|
|}]

type (_, _, _) eq3 = Refl3 : ('a, 'a, 'a) eq3

type  'a t'' = { a: 'a; b: (int, Foo.t, 'a) eq3 }
;;
[%%expect.type {|
type (_, _, _) eq3 = Refl3 : ('a, 'a, 'a) eq3
type 'a t'' = { a : 'a; b : (int, Foo.t, 'a) eq3; }
|}]

let () =
  match [] with
  | [ { a = 3; _ }; { b = Refl3 ; _ }] -> ()
  | _ -> ()
;;
[%%expect.type {|
|}]

let () =
  match [] with
  | [ { b = Refl3 ; _ }; { a = 3; _ } ] -> ()
  | _ -> ()
;;
[%%expect.type {|
|}]

(* Unify with 'a first *)

type  'a t_3 = { a: 'a; b: ('a, int, Foo.t) eq3 }
;;
[%%expect.type {|
type 'a t_3 = { a : 'a; b : ('a, int, Foo.t) eq3; }
|}]

let () =
  match [] with
  | [ { a = 3; _ }; { b = Refl3 ; _ }] -> ()
  | _ -> ()
[%%expect.type {|
|}]

let () =
  match [] with
  | [ { b = Refl3 ; _ }; { a = 3; _ } ] -> ()
  | _ -> ()
[%%expect.type {|
|}]


(*************)
(* Some more *)
(*************)

module M : sig type t end = struct type t = int end
module N : sig type t end = struct type t = int end
;;
[%%expect.type {|
module M : sig type t end
module N : sig type t end
|}]

type 'a foo = { x : 'a; eq : (M.t, N.t, 'a) eq3 };;
[%%expect.type {|
type 'a foo = { x : 'a; eq : (M.t, N.t, 'a) eq3; }
|}]

let foo x =
  match x with
  | { x = x; eq = Refl3 } -> x
;;
[%%expect.type {|
val foo : M.t foo -> M.t
|}]

let foo x =
  match x with
  | { x = (x : int); eq = Refl3 } -> x
;;
[%%expect.type {|
val foo : int foo -> int
|}]

let foo x =
  match x with
  | { x = (x : N.t); eq = Refl3 } -> x
;;
[%%expect.error {|
Line 3, characters 4-33:
3 |   | { x = (x : N.t); eq = Refl3 } -> x
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This pattern matches values of type "N.t foo"
       but a pattern was expected which matches values of type "'a"
       This instance of "M.t" is ambiguous:
       it would escape the scope of its equation
|}]
[%%expect.type {|
|}]

let foo x =
  match x with
  | { x = (x : string); eq = Refl3 } -> x
;;
[%%expect.type {|
val foo : string foo -> string
|}]

let bar x =
  match x with
  | { x = x; _ } -> x
;;
[%%expect.type {|
val bar : 'a foo -> 'a
|}]

let bar x =
  match x with
  | { x = (x : int); _ } -> x
;;
[%%expect.type {|
val bar : int foo -> int
|}]

let bar x =
  match x with
  | { x = (x : N.t); _ } -> x
;;
[%%expect.type {|
val bar : N.t foo -> N.t
|}]

let bar x =
  match x with
  | { x = (x : string); _ } -> x
;;
[%%expect.type {|
val bar : string foo -> string
|}]

(* #10822 *)
type t_4
type u = private t_4
type ('a, 'b) eq' = Refl : ('a, 'a) eq'
[%%expect.type {|
type t_4
type u = private t_4
type ('a, 'b) eq' = Refl : ('a, 'a) eq'
|}]

let foo (type s) x (Refl : (s, u) eq') =
  (x : s :> t_4)
[%%expect.type {|
val foo : 's -> ('s, u) eq' -> t_4
|}]

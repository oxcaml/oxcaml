(* TEST
 oxpect;
*)
(* [Some (f ())], or [None] after printing the exception that [f ()]
   raises, as the toplevel would, so that the items after it run too *)
let catch f =
  match f () with
  | x -> Some x
  | exception e ->
     Printf.printf "Exception: %s.\n" (Printexc.to_string e);
     None
[%%expect.type {|
val catch : (unit -> 'a) -> 'a option
|}];;


(* #9012 by Thomas Refis *)

type ab = A | B

module M : sig
  type mab = A | B
  type _ t = AB : ab t | MAB : mab t
  val ab : mab t
end = struct
  type mab = ab = A | B
  type _ t = AB : ab t | MAB : mab t
  let ab = AB
end
[%%expect.type {|
type ab = A | B
module M :
  sig type mab = A | B type _ t = AB : ab t | MAB : mab t val ab : mab t end
|}]

open M

let f (type x) (t1 : x t) (t2 : x t) (x : x) =
  match t1, t2, x with
  | AB,  AB, A -> 1
  | MAB, _, A -> 2
  | _,  AB, B -> 3
  | _, MAB, B -> 4
[%%expect.error {|
Line 3, characters 23-24:
3 | let f (type x) (t1 : x t) (t2 : x t) (x : x) =
                           ^
Error: Unbound type constructor "t"
|}]
[%%expect.type {|
|}]

let _ = catch @@ fun () -> ignore (f M.ab MAB A)
[%%expect.error {|
Line 1, characters 35-36:
1 | let _ = catch @@ fun () -> ignore (f M.ab MAB A)
                                       ^
Error: Unbound value "f"
|}]
[%%expect.type {|
|}]

(* variant *)

type _ ab = A | B

module M : sig
  type _ mab
  type _ t = AB : unit ab t | MAB : unit mab t
  val ab : unit mab t
  val a : 'a mab
  val b : 'a mab
end = struct
  type 'a mab = 'a ab = A | B
  type _ t = AB : unit ab t | MAB : unit mab t
  let ab = AB
  let a = A
  let b = B
end;;
[%%expect.type {|
type _ ab = A | B
module M :
  sig
    type _ mab
    type _ t = AB : unit ab t | MAB : unit mab t
    val ab : unit mab t
    val a : 'a mab
    val b : 'a mab
  end
|}]

open M

(* The second clause isn't redundant *)
let f (type x) (t1 : x t) (t2 : x t) (x : x) =
  match t1, t2, x with
  | AB,  AB, A -> 1
  | _, AB, A -> 2
  | _, AB, B -> 3
  | _, MAB, _ -> 4;;
[%%expect.error {|
Line 4, characters 23-24:
4 | let f (type x) (t1 : x t) (t2 : x t) (x : x) =
                           ^
Error: Unbound type constructor "t"
|}]
[%%expect.type {|
|}]

(* the answer shouldn't be 3 *)
let x = f MAB M.ab M.a;;
[%%expect.error {|
Line 1, characters 8-9:
1 | let x = f MAB M.ab M.a;;
            ^
Error: Unbound value "f"
|}]
[%%expect.type {|
|}]

(* using records *)

type ab = { a : int }

module M : sig
  type mab = { a : int }

  type _ t = AB : ab t | MAB : mab t

  val a : mab
  val ab : mab t
end = struct
  type mab = ab = { a : int }

  type _ t = AB : ab t | MAB : mab t

  let a = { a = 42 }
  let ab = AB
end;;
[%%expect.type {|
type ab = { a : int; }
module M :
  sig
    type mab = { a : int; }
    type _ t = AB : ab t | MAB : mab t
    val a : mab
    val ab : mab t
  end
|}]

open M

let f (type x) (t1 : x t) (t2 : x t) (x : x) =
  match t1, t2, x with
  | AB,  AB, { a = _ } -> 1
  | MAB, _,  { a = _ } -> 2
  | _,  AB,  { a = _ } -> 3
  | _, MAB,  { a = _ } -> 4;;
[%%expect.error {|
Line 3, characters 23-24:
3 | let f (type x) (t1 : x t) (t2 : x t) (x : x) =
                           ^
Error: Unbound type constructor "t"
|}]
[%%expect.type {|
|}]

let p = f M.ab MAB { a = 42 };;
[%%expect.error {|
Line 1, characters 8-9:
1 | let p = f M.ab MAB { a = 42 };;
            ^
Error: Unbound value "f"
|}]
[%%expect.type {|
|}]


(* #9019 by Leo White *)

type _ a_or_b =
  A_or_B : [< `A of string | `B of int] a_or_b

type _ a =
  | A : [> `A of string] a
  | Not_A : _ a

let f (type x) (a : x a) (a_or_b : x a_or_b) (x : x) =
  match a, a_or_b, x with
  | Not_A, A_or_B, `B i -> print_int i
  | _, A_or_B, `A s -> print_string s
[%%expect.warn {|
Lines 9-11, characters 2-37:
 9 | ..match a, a_or_b, x with
10 |   | Not_A, A_or_B, `B i -> print_int i
11 |   | _, A_or_B, `A s -> print_string s
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(A, A_or_B, `B _)"
|}]
[%%expect.type {|
type _ a_or_b = A_or_B : [< `A of string | `B of int ] a_or_b
type _ a = A : [> `A of string ] a | Not_A : 'a a
val f : 'x a -> ('x a_or_b -> 'x -> unit) @ local
|}]

let _ = catch @@ fun () -> f A A_or_B (`B 0)
[%%expect.output {|
Exception: File "", line 9, characters 2-7: Pattern matching failed.
|}]
[%%expect.type {|
- : unit option
|}]


(* Another example *)
type (_, _) b =
  | A : ([< `A ], 'a) b
  | B : ([< `B of 'a], 'a) b

type _ ty =
  | String_option : string option ty

let f (type x) (type y) (b : (x, y ty) b) (x : x) (y : y) =
  match b, x, y with
  | B, `B String_option, Some s -> print_string s
  | A, `A, _ -> ()
[%%expect.warn {|
Lines 9-11, characters 2-18:
 9 | ..match b, x, y with
10 |   | B, `B String_option, Some s -> print_string s
11 |   | A, `A, _ -> ()
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched:
    "(B, `B String_option, None)"
|}]
[%%expect.type {|
type (_, _) b = A : ([< `A ], 'a) b | B : ([< `B of 'a ], 'a) b
type _ ty = String_option : string option ty
val f : ('x, 'y ty) b -> ('x -> 'y -> unit) @ local
|}]

let _ = catch @@ fun () -> f B (`B String_option) None
[%%expect.output {|
Exception: File "", line 9, characters 2-7: Pattern matching failed.
|}]
[%%expect.type {|
- : unit option
|}]

(* More polymorphic variants *)

type 'a a = private [< `A of 'a];;
let f (x : _ a) = match x with `A None -> ();;
[%%expect.warn {|
Line 2, characters 18-44:
2 | let f (x : _ a) = match x with `A None -> ();;
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "`A (Some _)"
|}]
[%%expect.type {|
type 'a a = private [< `A of 'a ]
val f : ('a : any). 'a option a -> unit
|}]

let f (x : [> `A] a) = match x with `A `B -> ();;
[%%expect.warn {|
Line 1, characters 23-47:
1 | let f (x : [> `A] a) = match x with `A `B -> ();;
                           ^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "`A `A"
|}]
[%%expect.type {|
val f : [< `A | `B > `A ] a -> unit
|}]

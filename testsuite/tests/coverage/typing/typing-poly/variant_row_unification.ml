(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/variant_row_unification.ml, an expect test. *)

(* Unification of polymorphic variant rows. *)

(* A private row type unifies with a row that has no other tags. *)
type t = private [> `A ]
[%%expect.type {|
type t = private [> `A ]
|}]
let f (x : t) = (x : [> `A ])
[%%expect.type {|
val f : t -> [> `A ]
|}]
let g (x : t) = [x; `A]
[%%expect.type {|
val g : t -> t list
|}]
let h (x : t) = [`A; x]
[%%expect.type {|
val h : t -> t list
|}]


(* A tag made absent in one row is absent in rows unified with it. *)
let f (x : [< `A | `B]) (y : [< `A | `B]) = ignore (x : [< `A]); [y; x]
[%%expect.type {|
val f : ([< `A ] as 'a) -> ('a -> 'a list) @ local
|}]


let f (x : [< `A | `B]) (y : [< `A | `B]) =
  ignore (x : [< `A]); ignore (y : [< `A]); [x; y]
[%%expect.type {|
val f : ([< `A ] as 'a) -> ('a -> 'a list) @ local
|}]


(* A conjunction of no argument and an argument can't be satisfied: such a tag
   is only allowed to be absent. *)
(* CR-someday: an object type with such a conjunction in a polymorphic method
   is not compatible with itself. *)
let f (x : < m : 'a. ([< `A of & int] as 'a) -> unit >) =
  (x : < m : 'a. ([< `A of & int] as 'a) -> unit >)
[%%expect.error {|
File "_", line 1, characters 3-4:
Error: The value x has type < m : 'a. ([< `A of & int ] as 'a) -> unit >
       but an expression was expected of type
         < m : 'b. ([< `A of & int ] as 'b) -> unit >
       Types for tag `A are incompatible
|}]


(* A row made absent in two types that are unified. *)
let f : ([< `A | `B ] as 'a) -> ([< `A ] as 'a) -> unit = fun _ _ -> ()
[%%expect.type {|
val f : ([< `A ] as 'a) -> 'a -> unit
|}]


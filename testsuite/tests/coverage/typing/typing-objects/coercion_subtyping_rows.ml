(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/coercion_subtyping_rows.ml, an expect test. *)

(* A coercion of an expression of known type checks that its type is a
   subtype of the target type. For polymorphic variants that are not exact,
   the source must have at most the tags of the target, with subtypes as
   arguments. *)

class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
class d = object method m = 1 method n = 2 end
[%%expect.type {|
class d : object method m : int method n : int end
|}]


let f (x : [< `A of d | `B]) = (x :> [`A of c | `B])
[%%expect.type {|
val f : [< `A of d & #c | `B ] -> [ `A of c | `B ]
|}]


(* When the target is not an exact variant, the coercion is checked by
   unification. *)
let f (x : [`A of d]) = (x : [`A of d] :> [< `A of c])
[%%expect.error {|
File "_", line 1, characters 24-54:
Error: Type [ `A of d ] is not a subtype of [< `A of c ]
       Type d = < m : int; n : int > is not compatible with type
         c = < m : int >
       The second object type has no method n
|}]


(* Exact types must have the same arguments. *)
let f (x : [`A | `B of int]) = (x : [`A | `B of int] :> [`A | `B])
[%%expect.error {|
File "_", line 1, characters 31-66:
Error: Type [ `A | `B of int ] is not a subtype of [ `A | `B ]
       Types for tag `B are incompatible
|}]


let f (x : [`A]) = (x : [`A] :> [`A of int])
[%%expect.error {|
File "_", line 1, characters 19-44:
Error: Type [ `A ] is not a subtype of [ `A of int ]
       Types for tag `A are incompatible
|}]


(* A type with fewer tags is a subtype. *)
let f x = (x : [< `A of int] :> [`A of int | `B])
[%%expect.type {|
val f : [< `A of int ] -> [ `A of int | `B ]
|}]


(* A conjunction of types is a subtype if one of them is. *)
let f (x : [< `A of int & string]) = (x :> [`A of int])
[%%expect.type {|
val f : [< `A of int & string ] -> [ `A of int ]
|}]


(* Universally quantified rows: the argument of a method is contravariant. *)
let f (x : < m : 'r. ([< `A of d] as 'r) -> unit >) =
  (x :> < m : 'r. ([< `A of c] as 'r) -> unit >)
[%%expect.error {|
File "_", line 1, characters 2-48:
Error: Type < m : 'a. ([< `A of d ] as 'a) -> unit > is not a subtype of
         < m : 'b. ([< `A of c ] as 'b) -> unit >
       Type c = < m : int > is not a subtype of d = < m : int; n : int >
       The first object type has no method n
|}]


let f (x : < m : 'r. ([< `A of d | `B > `A] as 'r) -> unit >) =
  (x :> < m : 'r. ([< `A of c | `B > `A] as 'r) -> unit >)
[%%expect.error {|
File "_", line 1, characters 2-58:
Error: Type < m : 'a. ([< `A of d | `B > `A ] as 'a) -> unit >
       is not a subtype of < m : 'b. ([< `A of c | `B > `A ] as 'b) -> unit >
       Type c = < m : int > is not a subtype of d = < m : int; n : int >
       The first object type has no method n
|}]


let f (x : < m : 'r. ([< `A | `B > `A] as 'r) -> unit >) =
  (x :> < m : 'r. ([< `A | `B ] as 'r) -> unit >)
[%%expect.error {|
File "_", line 1, characters 2-49:
Error: Type < m : 'a. ([< `A | `B > `A ] as 'a) -> unit > is not a subtype of
         < m : 'b. ([< `A | `B ] as 'b) -> unit >
       The first variant type is bound to the universal type variable 'c,
       it may not allow the tag(s) `A
|}]


(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/coercion_shapes.ml, an expect test. *)

(* Coercions through the various type formers. A single coercion [(e :> t)]
   of an expression of unknown type enlarges [t] to the types that may be
   coerced to it; a double coercion [(e : t1 :> t2)] checks that [t1] is a
   subtype of [t2]. *)

class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
class d = object method m = 1 method n = 2 end
[%%expect.type {|
class d : object method m : int method n : int end
|}]


(* Single coercions. *)

let f x = (x :> #(c * int))
[%%expect.type {|
val f : #(#c * int) -> #(c * int)
|}]

let f x = (x :> c box)
[%%expect.type {|
val f : #c box -> c box
|}]

let f x = (x :> < m : 'a. 'a -> c >)
[%%expect.type {|
val f : < m : 'a. 'a -> #c; .. > -> < m : 'a. 'a -> c >
|}]

let f x = (x :> < >)
[%%expect.type {|
val f : < .. > -> <  >
|}]

let f x = (x :> < m : int; n : < > >)
[%%expect.type {|
val f : < m : int; n : < .. >; .. > -> < m : int; n : <  > >
|}]

let f x = (x :> c -> c)
[%%expect.type {|
val f : (c -> #c) -> c -> c
|}]

let f x = (x :> (c -> unit) -> unit)
[%%expect.type {|
val f : ((#c -> unit) -> unit) -> (c -> unit) -> unit
|}]

let f x = (x :> c list)
[%%expect.type {|
val f : #c list -> c list
|}]

let f x = (x :> c * c)
[%%expect.type {|
val f : #c * #c -> c * c
|}]

let f x = (x :> #c)
[%%expect.type {|
val f : (#c as 'a) -> 'a
|}]

let f x = (x :> [ `A of c | `B ])
[%%expect.type {|
val f : [< `A of #c | `B ] -> [ `A of c | `B ]
|}]

let f x = (x :> ([ `A of c | `B ] -> unit))
[%%expect.type {|
val f : ([> `A of c | `B ] -> unit) -> [ `A of c | `B ] -> unit
|}]

let f x = (x :> (< m : 'a -> c > as 'a))
[%%expect.type {|
val f : < m : (< m : 'a -> c > as 'a) -> #c; .. > -> 'a
|}]


(* The variance of type parameters decides how they are enlarged. *)

type -'a contra = C of ('a -> unit)
[%%expect.type {|
type 'a contra = C of ('a -> unit)
|}]
let f x = (x :> c contra)
[%%expect.type {|
val f : c contra -> c contra
|}]

type 'a inv = { mutable i : 'a }
[%%expect.type {|
type 'a inv = { mutable i : 'a; }
|}]
let f x = (x :> c inv)
[%%expect.type {|
val f : c inv -> c inv
|}]

type 'a ph = P
[%%expect.type {|
type 'a ph = P
|}]
let f x = (x :> c ph)
[%%expect.type {|
val f : 'a ph -> c ph
|}]


(* Double coercions. *)

let f (x : #(d * int)) = (x : #(d * int) :> #(c * int))
[%%expect.type {|
val f : #(d * int) -> #(c * int)
|}]

let f (x : d box) = (x : d box :> c box)
[%%expect.type {|
val f : d box -> c box
|}]

let f (x : (a:d * int)) = (x : (a:d * int) :> (b:c * int))
[%%expect.error {|
File "_", line 1, characters 26-58:
Error: Type a:d * int is not a subtype of b:c * int
|}]

let f (x : #(a:d * int)) = (x : #(a:d * int) :> #(b:c * int))
[%%expect.error {|
File "_", line 1, characters 27-61:
Error: Type #(a:d * int) is not a subtype of #(b:c * int)
|}]

let f (x : (a:d * int)) = (x : (a:d * int) :> (c * int * int))
[%%expect.error {|
File "_", line 1, characters 26-62:
Error: Type a:d * int is not a subtype of c * int * int
|}]

let f (x : c contra) = (x : c contra :> d contra)
[%%expect.type {|
val f : c contra -> d contra
|}]

let f (x : c ph) = (x : c ph :> d ph)
[%%expect.type {|
val f : c ph -> d ph
|}]

let f (x : d inv) = (x : d inv :> c inv)
[%%expect.error {|
File "_", line 1, characters 20-40:
Error: Type d inv is not a subtype of c inv
       The second object type has no method n
|}]

type t = private [> `A ]
[%%expect.type {|
type t = private [> `A ]
|}]
let f (x : t) = (x : t :> t)
[%%expect.type {|
val f : t -> t
|}]

let f (x : < m : 'a. 'a -> d >) =
  (x : < m : 'a. 'a -> d > :> < m : 'a. 'a -> c >)
[%%expect.type {|
val f : < m : 'a. 'a -> d > -> < m : 'a. 'a -> c >
|}]

let f (x : < m : 'a. 'a -> 'a >) =
  (x : < m : 'a. 'a -> 'a > :> < m : 'a 'b. 'a -> 'b >)
[%%expect.error {|
File "_", line 1, characters 2-55:
Error: Type < m : 'a. 'a -> 'a > is not a subtype of < m : 'a 'b. 'a -> 'b >
       Type 'a is not a subtype of 'b
|}]

let f (x : < m : 'a 'b. 'a -> 'b >) =
  (x : < m : 'a 'b. 'a -> 'b > :> < m : 'a. 'a -> 'a >)
[%%expect.error {|
File "_", line 1, characters 2-55:
Error: Type < m : 'a 'b. 'a -> 'b > is not a subtype of < m : 'a. 'a -> 'a >
       Type 'b is not a subtype of 'a
|}]

let f (x : < m : int; n : int >) =
  (x : < m : int; n : int > :> < m : int; .. >)
[%%expect.type {|
val f : < m : int; n : int > -> < m : int; n : int >
|}]

let f (x : < m : int; .. >) =
  (x : < m : int; .. > :> < m : int; n : int; .. >)
[%%expect.type {|
val f : (< m : int; n : int; .. > as 'a) -> 'a
|}]

let f (x : [`A of d | `B]) = (x : [`A of d | `B] :> [`A of c | `B | `C])
[%%expect.type {|
val f : [ `A of d | `B ] -> [ `A of c | `B | `C ]
|}]

let f (x : [< `A of d | `B > `A]) =
  (x : [< `A of d | `B > `A] :> [`A of c | `B | `C])
[%%expect.type {|
val f : [< `A of d | `B > `A ] -> [ `A of c | `B | `C ]
|}]

let f (x : [`A of d]) = (x : [`A of d] :> [`A | `B])
[%%expect.error {|
File "_", line 1, characters 24-52:
Error: Type [ `A of d ] is not a subtype of [ `A | `B ]
       Types for tag `A are incompatible
|}]

let f (x : [< `A of d ]) = (x : [< `A of d ] :> [ `A of c ])
[%%expect.type {|
val f : [< `A of d ] -> [ `A of c ]
|}]

let f (x : [< `A of d | `B ]) = (x : [< `A of d | `B ] :> [ `A of c ])
[%%expect.error {|
File "_", line 1, characters 32-70:
Error: Type [< `A of d ] is not a subtype of [ `A of c ]
       Type d = < m : int; n : int > is not compatible with type
         c = < m : int >
       The second object type has no method n
|}]

let f (x : < m : 'r. ([< `A of d | `B ] as 'r) -> unit >) =
  (x : < m : 'r. ([< `A of d | `B ] as 'r) -> unit >
     :> < m : 'r. ([< `A of d | `B ] as 'r) -> unit >)
[%%expect.type {|
val f :
  < m : 'a. ([< `A of d | `B ] as 'a) -> unit > ->
  < m : 'b. ([< `A of d | `B ] as 'b) -> unit >
|}]

let f (x : < m : 'r. ([< `A of d | `B ] as 'r) -> unit >) =
  (x : < m : 'r. ([< `A of d | `B ] as 'r) -> unit >
     :> < m : 'r. ([< `A of c | `B ] as 'r) -> unit >)
[%%expect.error {|
File "_", lines 1-2, characters 2-54:
Error: Type < m : 'a. ([< `A of d | `B ] as 'a) -> unit > is not a subtype of
         < m : 'b. ([< `A of c | `B ] as 'b) -> unit >
       Type c = < m : int > is not a subtype of d = < m : int; n : int >
       The first object type has no method n
|}]

let f (x : < m : 'r. ([> `A of d ] as 'r) -> unit >) =
  (x : < m : 'r. ([> `A of d ] as 'r) -> unit >
     :> < m : 'r. ([> `A of c ] as 'r) -> unit >)
[%%expect.error {|
File "_", lines 1-2, characters 2-49:
Error: Type < m : 'a. ([> `A of d ] as 'a) -> unit > is not a subtype of
         < m : 'b. ([> `A of c ] as 'b) -> unit >
       Type c = < m : int > is not a subtype of d = < m : int; n : int >
       The first object type has no method n
|}]

let f (x : < m : 'r. ([< `A | `B > `A ] as 'r) -> unit >) =
  (x : < m : 'r. ([< `A | `B > `A ] as 'r) -> unit >
     :> < m : 'r. ([< `A | `B > `A ] as 'r) -> unit >)
[%%expect.type {|
val f :
  < m : 'a. ([< `A | `B > `A ] as 'a) -> unit > ->
  < m : 'b. ([< `A | `B > `A ] as 'b) -> unit >
|}]


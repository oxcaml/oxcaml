(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/generalization_corner_cases.ml, an expect test. *)

(* The relaxed value restriction generalizes variables in positions where the
   type doesn't use them. *)

type 'a ab = int
[%%expect.type {|
type 'a ab = int
|}]
let x = (fun y -> y) (1 : 'a ab)
[%%expect.type {|
val x : 'a ab
|}]

type (+-'a, +'b) abs
[%%expect.type {|
type (+-'a, +'b) abs
|}]
let x = (fun y -> y) (Obj.magic 0 : ('a, 'b) abs)
[%%expect.type {|
val x : ('a, 'b) abs
|}]


(* Type variables in a declaration must be bound by its parameters. *)

type 'a t = A of 'a constraint 'a = 'b list
[%%expect.type {|
type 'a t = A of 'a constraint 'a = 'b list
|}]
type 'a t2 = { f : 'b } constraint 'a = 'c
[%%expect.error {|
File "_", line 1, characters 19-21:
Error: The type variable 'b is unbound in this type declaration.
|}]

type 'a ext = ..
[%%expect.type {|
type 'a ext = ..
|}]
type 'a ext += A of 'b
[%%expect.error {|
File "_", line 1, characters 20-22:
Error: The type variable 'b is unbound in this type declaration.
|}]

type 'a ext += B of < m : int; .. >
[%%expect.error {|
File "_", line 1, characters 15-35:
Error: A type variable is unbound in this extension constructor.
       In type < m : int; .. > as 'a the variable 'a is unbound
|}]


(* Types that escape their scope are replaced by their expansion. *)

module N = struct module type S = sig val x : int end end
[%%expect.type {|
module N : sig module type S = sig val x : int end end
|}]
let f x = let module M = N in (x : (module M.S))
[%%expect.type {|
val f : (module N.S) -> (module N.S)
|}]

let r = ref []
[%%expect.type {|
val r : < m : int > list ref
|}]
let f () =
  let module M = struct class c = object method m = 1 end end in
  r := [new M.c]
[%%expect.type {|
val f : unit -> unit
|}]


(* A variable of an or-pattern can't have the type of an existential, even if
   an equation makes it equal to a type outside its scope. *)

type (_, _) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]
type t = A : 'a * ('a, int) eq -> t | B : int -> t
[%%expect.type {|
type t = A : 'a * ('a, int) eq -> t | B : int -> t
|}]
let f = function A (x, Refl) | B x -> x
[%%expect.error {|
File "_", line 1, characters 20-21:
Error: This pattern matches values of type $a
       This instance of int is ambiguous:
       it would escape the scope of its equation
       Hint: $a is an existential type bound by the constructor A.
|}]


(* The spine of the methods of a class is generalized. *)

module type S = sig end
[%%expect.type {|
module type S = sig end
|}]
class c = object
  method a (x : #(int * int)) = ()
  method b (x : (module S)) = ()
  method d = fun (x : int) -> (x, x)
  method e : #(int * int) -> unit = fun _ -> ()
  method f : (module S) -> unit = fun _ -> ()
end
[%%expect.type {|
class c :
  object
    method a : #(int * int) -> unit
    method b : (module S) -> unit
    method d : int -> int * int
    method e : #(int * int) -> unit
    method f : (module S) -> unit
  end
|}]


(* An application of ["%ignore"] whose argument has a polymorphic type isn't
   treated specially. *)

external ig : ('a. 'a -> 'a) -> unit = "%ignore"
[%%expect.type {|
external ig : ('a. 'a -> 'a) -> unit = "%ignore"
|}]
let x = ig (fun x -> x)
[%%expect.type {|
val x : unit
|}]


(* Escaping local types in [let module]. *)

let f () = let module M = N in (module struct let x = 1 end : M.S)
[%%expect.type {|
val f : unit -> (module N.S)
|}]
let g () =
  let module M = struct module type S = sig end end in
  (module struct end : M.S)
[%%expect.error {|
File "_", line 2, characters 2-27:
Error: This expression has type (module M.S)
       but an expression was expected of type 'a
       The module type M.S would escape its scope
|}]


(* Functor applications to structures replace the parameter's types. *)

module F (X : sig type u end) = struct
  type t = private [> `A of X.u ]
  class c = object val v : X.u list = [] method m : X.u list = [] end
  class type ct = object end
end
[%%expect.type {|
module F :
  functor (X : sig type u end) ->
    sig
      type t = private [> `A of X.u ]
      class c : object val v : X.u list method m : X.u list end
      class type ct = object  end
    end
|}]
module G = F (struct type u = int end)
[%%expect.type {|
module G :
  sig
    type t = private [> `A of int ]
    class c : object val v : int list method m : int list end
    class type ct = object  end
  end
|}]

module F (X : sig class type ct = object end end) = struct
  class type d = object inherit X.ct end
  class e : d = object end
end
[%%expect.type {|
module F :
  functor (X : sig class type ct = object  end end) ->
    sig class type d = object  end class e : d end
|}]
module G = F (struct class type ct = object end end)
[%%expect.type {|
module G : sig class type d = object  end class e : d end
|}]


(* An object type named after a local class loses its name when it escapes. *)

let f x =
  let module M = struct class c = object method m = 1 end end in
  (x : #M.c)
[%%expect.type {|
val f : (< m : int; .. > as 'a) -> 'a
|}]


(* The row of a variant containing [self] is generalized with it. *)

class ['a] c = object (self : 'a) method m : [`A of 'a | `B] = `A self end
[%%expect.type {|
class ['a] c :
  object ('a)
    constraint 'a = < m : [ `A of 'a | `B ]; .. >
    method m : [ `A of 'a | `B ]
  end
|}]


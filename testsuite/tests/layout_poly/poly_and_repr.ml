(* TEST
   flags = "-extension layout_poly_alpha";
   oxpect;
*)

exception Force_type
;;

(** Instantiation. Currently fails, will pass in the future. *)
let const_one : (repr_ 'a). 'a -> int =
  let f x = 1 in f
;;
[%%expect.error {|
Line 6, characters 17-18:
6 |   let f x = 1 in f
                     ^
Error: The value "f" has type "'b -> int" but an expression was expected of type
         "(repr_ 'a). 'a -> int"
|}]
[%%expect.type {|
exception Force_type
|}];;

(** [(repr_ 'a). t] and [t] do not unify. *)
let const_one_with_fun : (repr_ 'a). 'a -> int =
  fun (x : any) -> 1
;;
[%%expect.error {|
Line 2, characters 2-20:
2 |   fun (x : any) -> 1
      ^^^^^^^^^^^^^^^^^^
Error: This expression should not be a function, the expected type is
       "(repr_ 'a). 'a -> int"
|}]
[%%expect.type {|
|}];;

(** Polymorphic identity, should succeed with [let]. Currently fails. *)
let ident : (repr_ 'a). 'a -> 'a =
  let f x = x in f
;;
[%%expect.error {|
Line 2, characters 17-18:
2 |   let f x = x in f
                     ^
Error: The value "f" has type "'b -> 'b" but an expression was expected of type
         "(repr_ 'a). 'a -> 'a"
|}]
[%%expect.type {|
|}];;

(** Polymorphic identity, fails with [fun x -> x]. *)
let ident : (repr_ 'a). 'a -> 'a =
  fun x -> x
;;
[%%expect.error {|
Line 2, characters 2-12:
2 |   fun x -> x
      ^^^^^^^^^^
Error: This expression should not be a function, the expected type is
       "(repr_ 'a). 'a -> 'a"
|}]
[%%expect.type {|
|}];;

(** These test the interaction between Tpoly and Trepr. *)

let const_fun_repr_arg : ((repr_ 'a). 'a -> unit) -> unit =
  fun _ -> ();;
[%%expect.type {|
val const_fun_repr_arg : ((repr_ 'a). 'a -> unit) -> unit
|}]

let poly_and_repr_1 : 'b. ((repr_ 'a). 'a -> 'b -> unit) -> unit =
  fun _ -> ();;
[%%expect.type {|
val poly_and_repr_1 : ((repr_ 'a). 'a -> 'b -> unit) -> unit
|}]

let poly_and_repr_2 : ('b : any). ((repr_ 'a). 'a -> 'b -> unit) -> unit =
  fun _ -> ();;
[%%expect.type {|
val poly_and_repr_2 : ('b : any). ((repr_ 'a). 'a -> 'b -> unit) -> unit
|}]

let poly_and_repr_3 : ((repr_ 'a). 'a -> 'b -> unit) -> unit =
  fun _ -> ();;
[%%expect.type {|
val poly_and_repr_3 : ('b : any). ((repr_ 'a). 'a -> 'b -> unit) -> unit
|}]

let poly_and_repr_4 : ('b : value). ((repr_ 'a). 'a -> 'b -> unit) -> unit =
  fun _ -> ();;
[%%expect.type {|
val poly_and_repr_4 : ((repr_ 'a). 'a -> 'b -> unit) -> unit
|}]

(** [Tpoly] is not an instance of [Trepr]. *)
module Test_1 : sig
  val x : ((repr_ 'a). 'a -> unit) -> unit
end = struct
  let x (_ : 'a. 'a -> unit) = ()
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let x (_ : 'a. 'a -> unit) = ()
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val x : ('a. 'a -> unit) -> unit end
       is not included in
         sig val x : ((repr_ 'a). 'a -> unit) -> unit end
       Values do not match:
         val x : ('a. 'a -> unit) -> unit
       is not included in
         val x : ((repr_ 'a). 'a -> unit) -> unit
       The type "('a. 'a -> unit) -> unit" is not compatible with the type
         "((repr_ 'a). 'a -> unit) -> unit"
       Type "'a -> unit" is not compatible with type "(repr_ 'a0). 'a0 -> unit"
|}]
[%%expect.type {|
|}]

(** [Trepr] is not an instance of [Tpoly]. *)
module Test_2 : sig
  val x : ('a. 'a -> unit) -> unit
end = struct
  let x (_ : (repr_ 'a). 'a -> unit) = ()
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let x (_ : (repr_ 'a). 'a -> unit) = ()
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val x : ((repr_ 'a). 'a -> unit) -> unit end
       is not included in
         sig val x : ('a. 'a -> unit) -> unit end
       Values do not match:
         val x : ((repr_ 'a). 'a -> unit) -> unit
       is not included in
         val x : ('a. 'a -> unit) -> unit
       The type "((repr_ 'a). 'a -> unit) -> unit"
       is not compatible with the type "('a. 'a -> unit) -> unit"
       Type "(repr_ 'a). 'a -> unit" is not compatible with type "'a -> unit"
|}]
[%%expect.type {|
|}]

(** Is alpha-conversion performed? *)
module Test_3 (X : sig val f : (repr_ 'a). 'a -> unit end)
  : sig val f : (repr_ 'b). 'b -> unit end
  = X
[%%expect.type {|
module Test_3 :
  functor (X : sig val f : (repr_ 'a). 'a -> unit end) ->
    sig val f : (repr_ 'b). 'b -> unit end
|}]

module Test_3'' (X : sig val f : (repr_ 'a). 'a -> unit end)
  : sig val f : (repr_ 'b). 'b -> 'b end
  = X
[%%expect.error {|
Line 3, characters 4-5:
3 |   = X
        ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : (repr_ 'a). 'a -> unit end
       is not included in
         sig val f : (repr_ 'b). 'b -> 'b end
       Values do not match:
         val f : (repr_ 'a). 'a -> unit
       is not included in
         val f : (repr_ 'b). 'b -> 'b
       The type "(repr_ 'a). 'a -> unit" is not compatible with the type
         "(repr_ 'b). 'b -> 'b"
       Type "unit" is not compatible with type "'b"
|}]
[%%expect.type {|
|}]

(** Test alpha conversion for multiple variables. *)
module Test_3' (X : sig val f : (repr_ 'a) (repr_ 'b). 'a -> 'b end)
  : sig val f : (repr_ 'c) (repr_ 'd). 'c -> 'd end
  = X
[%%expect.type {|
module Test_3' :
  functor (X : sig val f : (repr_ 'a) (repr_ 'b). 'a -> 'b end) ->
    sig val f : (repr_ 'c) (repr_ 'd). 'c -> 'd end
|}]

(* CR-someday layout-polymorphism zqian: we might wanna support this via coercion *)
(** [repr_]-bound type variable subtyping is handled reasonably. *)
module Test_4 (X : sig val f : (repr_ 'a). 'a -> unit end)
  : sig val f : (repr_ 'b). ('b -> 'b) -> unit end
  = X
[%%expect.error {|
Line 3, characters 4-5:
3 |   = X
        ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : (repr_ 'a). 'a -> unit end
       is not included in
         sig val f : (repr_ 'b). ('b -> 'b) -> unit end
       Values do not match:
         val f : (repr_ 'a). 'a -> unit
       is not included in
         val f : (repr_ 'b). ('b -> 'b) -> unit
       The type "(repr_ 'a). 'a -> unit" is not compatible with the type
         "(repr_ 'b). ('b -> 'b) -> unit"
       Type "'a" is not compatible with type "'b -> 'b"
|}]
[%%expect.type {|
|}]

(** Order of [repr_]-bound type variables matters. *)

(* CR layouts: consider improving error message (without the last line) *)
module Test_5 (X : sig val f : (repr_ 'a) (repr_ 'b). 'a -> 'b end)
  : sig val f : (repr_ 'a) (repr_ 'b). 'b -> 'a end
  = X
[%%expect.error {|
Line 6, characters 4-5:
6 |   = X
        ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : (repr_ 'a) (repr_ 'b). 'a -> 'b end
       is not included in
         sig val f : (repr_ 'a) (repr_ 'b). 'b -> 'a end
       Values do not match:
         val f : (repr_ 'a) (repr_ 'b). 'a -> 'b
       is not included in
         val f : (repr_ 'a) (repr_ 'b). 'b -> 'a
       The type "(repr_ 'a) (repr_ 'b). 'a -> 'b"
       is not compatible with the type "(repr_ 'a) (repr_ 'b). 'b -> 'a"
       Type "'a" is not compatible with type "'b"
|}]
[%%expect.type {|
|}]

module Test_5' (X : sig val f : (repr_ 'a) (repr_ 'b). 'a -> 'b end)
  : sig val f : (repr_ 'b) (repr_ 'a). 'b -> 'a end
  = X
[%%expect.type {|
module Test_5' :
  functor (X : sig val f : (repr_ 'a) (repr_ 'b). 'a -> 'b end) ->
    sig val f : (repr_ 'b) (repr_ 'a). 'b -> 'a end
|}]


(** This should pass and generate a module coercion.
    Currently not accepted.
    CR layout-polymorphism aivaskovic: internal ticket 6187. *)
module Test_6 (X : sig val f : (repr_ 'a). 'a -> unit end)
  : sig val f : 'a -> unit end
  = X
[%%expect.error {|
Line 3, characters 4-5:
3 |   = X
        ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : (repr_ 'a). 'a -> unit end
       is not included in
         sig val f : 'a -> unit end
       Values do not match:
         val f : (repr_ 'a). 'a -> unit
       is not included in
         val f : 'a -> unit
       The type "(repr_ 'a). 'a -> unit" is not compatible with the type
         "'b -> unit"
|}]
[%%expect.type {|
|}]

(** Check that type-checking works end-to-end. *)

let forced : (repr_ 'a). unit =
  raise Force_type
;;
[%%expect.output {|
Fatal error: exception Program.Force_type
[Process exit 2]
|}]
[%%expect.type {|
val forced : unit
|}];;

let forced2 : (repr_ 'a) (repr_ 'b). unit =
  raise Force_type
;;
[%%expect.type {|
val forced2 : unit
|}];;

let forced3 : (repr_ 'a) (repr_ 'b) (repr_ 'c). unit =
  raise Force_type
;;
[%%expect.type {|
val forced3 : unit
|}];;

type 'a r = {a : 'a}

(* test [flatten_sort] on [Sort.univar] *)
let x : (repr_ 'a). 'a r = {a = "hello"}
[%%expect.error {|
Line 4, characters 20-22:
4 | let x : (repr_ 'a). 'a r = {a = "hello"}
                        ^^
Error: This type "('a : a)" should be an instance of type "('b : value)"
       The layout of 'a is a
         because it's the layout polymorphic type.
       But the layout of 'a must be a value layout
         because of the definition of r at line 1, characters 0-20.
|}]
[%%expect.type {|
type 'a r = { a : 'a; }
|}]

type r = {a : int}

(* test [extract_concrete_typedecl] on [Trepr] *)
let f (r : (repr_ 'a). r) = r.a
[%%expect.error {|
Line 4, characters 28-29:
4 | let f (r : (repr_ 'a). r) = r.a
                                ^
Error: This expression has type "r" which is not a record type.
|}]
[%%expect.type {|
type r = { a : int; }
|}]

type t = Foo of { a : (repr_ 'a). 'a }
[%%expect.error {|
Line 1, characters 22-36:
1 | type t = Foo of { a : (repr_ 'a). 'a }
                          ^^^^^^^^^^^^^^
Error: Layout polymorphism is unsupported in this context.
|}]
[%%expect.type {|
|}]

type t = Foo of { a : (repr_ 'a). 'a -> 'a }
[%%expect.error {|
Line 1, characters 22-42:
1 | type t = Foo of { a : (repr_ 'a). 'a -> 'a }
                          ^^^^^^^^^^^^^^^^^^^^
Error: Layout polymorphism is unsupported in this context.
|}]
[%%expect.type {|
|}]

type 'a t = Foo of { a : (repr_ 'a). 'a t }
[%%expect.error {|
Line 1, characters 25-41:
1 | type 'a t = Foo of { a : (repr_ 'a). 'a t }
                             ^^^^^^^^^^^^^^^^
Error: Layout polymorphism is unsupported in this context.
|}]
[%%expect.type {|
|}]

type 'a t = Foo of { a : (repr_ 'a). ('a -> 'a) t }
[%%expect.error {|
Line 1, characters 25-49:
1 | type 'a t = Foo of { a : (repr_ 'a). ('a -> 'a) t }
                             ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout polymorphism is unsupported in this context.
|}]
[%%expect.type {|
|}]

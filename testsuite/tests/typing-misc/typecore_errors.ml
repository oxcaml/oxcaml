(* TEST
 oxpect;
 oxpect;
*)


(** Gives an example for every [raise(Error(_,_,_)] in typing/typecore.ml
    that is no covered by another test in the testsuite and does not
    require special flags or ppx.
*)

(** Illegal interval *)

let x = function 0. .. 1. -> ()
[%%expect.error {|
File "_", line 1, characters 17-25:
Error: Only character intervals and untagged character intervals are supported in patterns.
|}]
[%%expect.type {|
|}]

(** Constructor arity mismatch *)
let f = function None None -> 0

[%%expect.error {|
File "_", line 1, characters 17-26:
Error: The constructor None expects 0 argument(s),
       but is applied here to 1 argument(s)
|}]
[%%expect.type {|
|}]

let x = None None
[%%expect.error {|
File "_", line 1, characters 8-17:
Error: The constructor None expects 0 argument(s),
       but is applied here to 1 argument(s)
|}]
[%%expect.type {|
|}]

(** Inline record escape *)
type t = A of {x:int}
let f = function (A (x:_)) -> 0

[%%expect.error {|
File "_", line 1, characters 20-25:
Error: This form is not allowed as the type of the inlined record could escape.
|}]
[%%expect.type {|
|}]


(** Exception below toplevel *)
let f = function Some(exception Not_found) -> 0
[%%expect.error {|
File "_", line 1, characters 21-42:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]

(** Extension *)
let f = function [%ext] -> 0
[%%expect.error {|
File "_", line 1, characters 19-22:
Error: Uninterpreted extension 'ext'.
|}]
[%%expect.type {|
|}]


(** Unification error in type approx *)

let rec f x = ( (), () : _ -> _ -> _ )
[%%expect.error {|
File "_", line 1, characters 16-22:
Error: This expression has type 'a * 'b
       but an expression was expected of type 'c -> 'd -> 'e
|}]
[%%expect.type {|
|}]

let rec g x = ( ((), ()) : _ -> _ :> _ )
[%%expect.error {|
File "_", line 1, characters 16-24:
Error: This expression has type 'a * 'b
       but an expression was expected of type 'c -> 'd
|}]
[%%expect.type {|
|}]


(** No value clause *)

let f x = match x with exception Not_found -> ();;
[%%expect.error {|
File "_", line 1, characters 10-48:
Error: None of the patterns in this match expression match values.
|}]
[%%expect.type {|
|}]

(** Check duplicate *)
type r = { x : int }
let r = { x= 1; x= 1}

[%%expect.error {|
File "_", line 1, characters 8-21:
Error: The record field label x is defined several times
|}]
[%%expect.type {|
|}]

(** Non-mutable is non mutable *)
let () = { x = 1 }.x <- 2

[%%expect.error {|
File "_", line 1, characters 9-25:
Error: The record field x is not mutable
|}]
[%%expect.type {|
|}]


(** Invalid for loop *)

let () = for Some i = 3 to 4 do () done;
[%%expect.error {|
File "_", line 1, characters 13-19:
Error: Invalid for-loop index: only variables and _ are allowed.
|}]
[%%expect.type {|
|}]


(** Inherited methods not defined *)

class virtual v = object method virtual m: int end;;
class c = object(self)
  inherit v as super
  method m = 0
  method x: int = super#m
end;;

[%%expect.error {|
File "_", line 3, characters 18-23:
Error: This expression has no method m
|}]
[%%expect.type {|
|}]

(** New virtual class *)

let x = new v

[%%expect.error {|
File "_", line 1, characters 8-13:
Error: Cannot instantiate the virtual class v
|}]
[%%expect.type {|
|}]


(* Immutable instance variable cannot be mutated *)
let x = object val x = 1 method m = x<-0 end

[%%expect.error {|
File "_", line 1, characters 36-40:
Error: The instance variable x is not mutable
|}]
[%%expect.type {|
|}]

(** Self variables cannot be mutated *)
let x = object(self) method m = self <-0 end

[%%expect.error {|
File "_", line 1, characters 32-40:
Error: The value self is not an instance variable or mutable variable
|}]
[%%expect.type {|
|}]

(** Multiply override *)

class c = object val x = 0 method m: c = {< x=0; x=1 >} end

[%%expect.error {|
File "_", line 1, characters 41-55:
Error: The instance variable x is overridden several times
|}]
[%%expect.type {|
|}]

(** Override outside of classes *)

let f x = {< y = x >}

[%%expect.error {|
File "_", line 1, characters 10-21:
Error: This object duplication occurs outside a method definition
|}]
[%%expect.type {|
|}]


(** Unbound instance variable in object duplication *)

class c = object val x = 0 method m: c = {< y=1 >} end

[%%expect.error {|
File "_", line 1, characters 41-50:
Error: Unbound instance variable y
|}]
[%%expect.type {|
|}]


(** Not a packed type *)
module type empty = sig  end
let f (x:int) = ()
let x = f (module struct end)
[%%expect.error {|
File "_", line 1, characters 10-29:
Error: This expression is packed module, but the expected type is int
|}]
[%%expect.type {|
|}]


(** Builtin [%extension_constructor *)
type t = A
let x = [%extension_constructor A]
[%%expect.error {|
File "_", line 1, characters 32-33:
Error: This constructor is not an extension constructor.
|}]
[%%expect.type {|
|}]

let x = [%extension_constructor]
[%%expect.error {|
File "_", line 1, characters 8-32:
Error: Invalid [%extension_constructor] payload, a constructor is expected.
|}]
[%%expect.type {|
|}]

(** Invalid format *)
let x = format_of_string "%z"
[%%expect.error {|
File "_", line 1, characters 25-29:
Error: invalid format "%z": at character number 1, invalid conversion "%z"
|}]
[%%expect.type {|
|}]

(** Apply wrong label *)

let f ~x = x + 2
let y = f ~y:1
[%%expect.error {|
File "_", line 1, characters 13-14:
Error: The function applied to this argument has type x:int -> int
This argument cannot be applied with label ~y
|}]
[%%expect.type {|
|}]

let g f = f ~x:0 ~y:0; f ~y:0 ~x:0
[%%expect.error {|
File "_", line 1, characters 23-24:
Error: This function is applied to arguments
       in an order different from other calls.
       This is only allowed when the real type is known.
|}]
[%%expect.type {|
|}]

(** Inlined record *)
type t = A of { x: int }
let x = A 1
[%%expect.error {|
File "_", line 1, characters 8-11:
Error: This constructor expects an inlined record argument.
|}]
[%%expect.type {|
|}]

(** Illegal let rec *)
type 'a t = A of 'a
let rec A x = A (A ())

[%%expect.error {|
File "_", line 1, characters 8-11:
Error: Only variables are allowed as left-hand side of let rec
|}]
[%%expect.type {|
|}]

(** Non-linear pattern *)

let quadratic (x,x) = x * x
[%%expect.error {|
File "_", line 1, characters 17-18:
Error: Variable x is bound several times in this matching
|}]
[%%expect.type {|
|}]

(** Or-patter clash *)
type t = A of int | B of float|C
let f (A x|B x) = 0
[%%expect.error {|
File "_", line 1, characters 6-15:
Error: The variable x on the left-hand side of this or-pattern has type 
       int but on the right-hand side it has type float
|}]
[%%expect.type {|
|}]

(** Orphan pattern variable *)

let f (A x|C) = 0
[%%expect.error {|
File "_", line 1, characters 6-13:
Error: Variable x must occur on both sides of this | pattern
|}]
[%%expect.type {|
|}]


let f (A x|B y) = 0
[%%expect.error {|
File "_", line 1, characters 6-15:
Error: Variable x must occur on both sides of this | pattern
|}]
[%%expect.type {|
|}]

(** #t *)
type t = []
let f = function #t -> ()
[%%expect.error {|
File "_", line 1, characters 18-19:
Error: The type t is not a variant type
|}]
[%%expect.type {|
|}]

let f {x;x=y;x=z} = x
[%%expect.error {|
File "_", line 1, characters 6-17:
Error: The record field label x is defined several times
|}]
[%%expect.type {|
|}]

(** Coercion failure *)

let x = ([`B]:>[`A])
[%%expect.error {|
File "_", line 1, characters 9-13:
Error: This expression cannot be coerced to type [ `A ]; it has type
         [> `B ] list
       but is here used with type [< `A ]
|}]
[%%expect.type {|
|}]

(** Unbound instance variable *)

let o = object method m = instance <- 0 end

[%%expect.error {|
File "_", line 1, characters 26-39:
Error: Unbound instance variable or mutable variable instance
|}]
[%%expect.type {|
|}]


(** Hash collision *)
let x = function
  | `azdwbie -> ()
  | `c7diagq -> ()
[%%expect.error {|
File "_", line 2, characters 4-12:
Error: Variant tags `azdwbie and `c7diagq have the same hash value.
       Change one of them.
|}]
[%%expect.type {|
|}]


let x =  `azdwbie = `c7diagq
[%%expect.error {|
File "_", line 1, characters 20-28:
Error: Variant tags `azdwbie and `c7diagq have the same hash value.
       Change one of them.
|}]
[%%expect.type {|
|}]

type 'a x =
  | X: [>`azdwbie] x
  | Y: [>`c7diagq] x

let x  = function
  | X -> ()
  | Y  -> ()

[%%expect.error {|
File "_", line 2, characters 4-5:
Error: Variant tags `azdwbie and `c7diagq have the same hash value.
       Change one of them.
|}]
[%%expect.type {|
|}]


type t = {x:unit}
type s = {y:unit}
let f = function {x; y} -> x
[%%expect.error {|
File "_", line 1, characters 21-22:
Error: The record field y belongs to the type s
       but is mixed here with fields of type t
|}]
[%%expect.type {|
|}]


(** Error extension node *)

let x = [%ocaml.error "Expression error"]
[%%expect.error {|
File "_", line 1, characters 10-21:
Error: Expression error
|}]
[%%expect.type {|
|}]

let f [%ocaml.error "Pattern error"] = ()
[%%expect.error {|
File "_", line 1, characters 8-19:
Error: Pattern error
|}]
[%%expect.type {|
|}]

(* Too many arguments *)

let f: _ -> int = fun x y -> 0
[%%expect.error {|
File "_", line 1, characters 18-30:
Error: This function expects too many arguments, it should have type
       'a -> int
|}]
[%%expect.type {|
|}]

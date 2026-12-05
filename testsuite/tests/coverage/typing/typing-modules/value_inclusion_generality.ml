(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/value_inclusion_generality.ml, an expect test. *)

(* A value is included in a signature if its type is more general than the
   signature's ([Ctype.moregeneral]). *)

(* An abstract row can't be closed or opened. *)

module F (X : sig type t = private < m : int; .. > val x : t end) :
  sig val y : < m : int > end = struct let y = X.x end
[%%expect.error {|
File "_", line 1, characters 32-54:
Error: Signature mismatch:
       Modules do not match:
         sig val y : X.t end
       is not included in
         sig val y : < m : int > end
       Values do not match:
         val y : X.t
       is not included in
         val y : < m : int >
       The type X.t is not compatible with the type < m : int >
       The first object type has an abstract row, it cannot be closed
       File "<phrase_0>", line 1, characters 6-25: Expected declaration
       File "<phrase_0>", line 1, characters 43-44: Actual declaration
|}]


module F (X : sig type t = private < m : int; .. > val x : < m : int > end) :
  sig val y : X.t end = struct let y = X.x end
[%%expect.error {|
File "_", line 1, characters 24-46:
Error: Signature mismatch:
       Modules do not match:
         sig val y : < m : int > end
       is not included in
         sig val y : X.t end
       Values do not match:
         val y : < m : int >
       is not included in
         val y : X.t
       The type < m : int > is not compatible with the type X.t
       The second object type has an abstract row, it cannot be closed
       File "<phrase_1>", line 1, characters 6-17: Expected declaration
       File "<phrase_1>", line 1, characters 35-36: Actual declaration
|}]


(* [box] of a type variable may be instantiated to a boxed type, but a type
   doesn't become a box. *)

module M : sig val f : float -> unit end = struct let f (x : 'a box) = () end
[%%expect.type {|
module M : sig val f : float -> unit end
|}]


module M : sig val f : (int * int) -> unit end =
  struct let f (x : 'a box) = () end
[%%expect.type {|
module M : sig val f : int * int -> unit end
|}]


module M : sig val f : string -> unit end = struct let f (x : 'a box) = () end
[%%expect.error {|
File "_", line 1, characters 44-78:
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a : any). 'a box -> unit end
       is not included in
         sig val f : string -> unit end
       Values do not match:
         val f : ('a : any). 'a box -> unit
       is not included in
         val f : string -> unit
       The type 'a box -> unit is not compatible with the type string -> unit
       Type 'a box is not compatible with type string
       File "<phrase_4>", line 1, characters 15-37: Expected declaration
       File "<phrase_4>", line 1, characters 55-56: Actual declaration
|}]


module M : sig val f : 'a box -> unit end = struct let f (x : float) = () end
[%%expect.error {|
File "_", line 1, characters 44-77:
Error: Signature mismatch:
       Modules do not match:
         sig val f : float -> unit end
       is not included in
         sig val f : 'a box -> unit end
       Values do not match:
         val f : float -> unit
       is not included in
         val f : 'a box -> unit
       The type float -> unit is not compatible with the type 'a box -> unit
       Type float is not compatible with type 'a box
       Type float# is not compatible with type 'a
       File "<phrase_5>", line 1, characters 15-37: Expected declaration
       File "<phrase_5>", line 1, characters 55-56: Actual declaration
|}]


module M : sig val f : 'a box -> unit end =
  struct let f (x : int * int) = () end
[%%expect.error {|
File "_", line 1, characters 2-39:
Error: Signature mismatch:
       Modules do not match:
         sig val f : int * int -> unit end
       is not included in
         sig val f : 'a box -> unit end
       Values do not match:
         val f : int * int -> unit
       is not included in
         val f : 'a box -> unit
       The type int * int -> unit is not compatible with the type
         'a box -> unit
       Type int * int is not compatible with type 'a box
       Type #(int * int) is not compatible with type 'a
       File "<phrase_6>", line 1, characters 15-37: Expected declaration
       File "<phrase_6>", line 1, characters 13-14: Actual declaration
|}]


(* Labels of tuples must be the same. *)

module M : sig val x : x:int * y:int end = struct let x = ~x:1, ~z:2 end
[%%expect.error {|
File "_", line 1, characters 43-72:
Error: Signature mismatch:
       Modules do not match:
         sig val x : x:int * z:int end
       is not included in
         sig val x : x:int * y:int end
       Values do not match:
         val x : x:int * z:int
       is not included in
         val x : x:int * y:int
       The type x:int * z:int is not compatible with the type x:int * y:int
       File "<phrase_7>", line 1, characters 15-36: Expected declaration
       File "<phrase_7>", line 1, characters 54-55: Actual declaration
|}]


module M : sig val x : #(x:int * y:int) end =
  struct let x = #(~x:1, ~z:2) end
[%%expect.error {|
File "_", line 1, characters 2-34:
Error: Signature mismatch:
       Modules do not match:
         sig val x : #(x:int * z:int) end
       is not included in
         sig val x : #(x:int * y:int) end
       Values do not match:
         val x : #(x:int * z:int)
       is not included in
         val x : #(x:int * y:int)
       The type #(x:int * z:int) is not compatible with the type
         #(x:int * y:int)
       File "<phrase_8>", line 1, characters 15-39: Expected declaration
       File "<phrase_8>", line 1, characters 13-14: Actual declaration
|}]


(* Polymorphic variants: a conjunction of argument types may be specialized,
   a constant constructor can't take an argument, and absent tags may be
   added. *)

module M : sig val f : [< `A of int] -> unit end =
  struct let f = function `A -> () end
[%%expect.error {|
File "_", line 1, characters 2-38:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [< `A ] -> unit end
       is not included in
         sig val f : [< `A of int ] -> unit end
       Values do not match:
         val f : [< `A ] -> unit
       is not included in
         val f : [< `A of int ] -> unit
       The type [< `A ] -> unit is not compatible with the type
         [< `A of int ] -> unit
       Types for tag `A are incompatible
       File "<phrase_9>", line 1, characters 15-44: Expected declaration
       File "<phrase_9>", line 1, characters 13-14: Actual declaration
|}]


module M : sig val f : [ `B ] -> unit end =
  struct let f = function `A _ -> () | `B -> () end
[%%expect.type {|
module M : sig val f : [ `B ] -> unit end
|}]


module M : sig val f : [ `A of int | `B ] -> unit end =
  struct let f = function `A _ -> () | `B -> () end
[%%expect.type {|
module M : sig val f : [ `A of int | `B ] -> unit end
|}]


(* CR-someday: a type with a conjunction is not included in itself, and the
   error message of the last case shows the implementation's type after it
   was changed by the check. *)
module M : sig val f : [< `A of int & string ] -> unit end =
  struct let f : [< `A of int & string ] -> unit = fun _ -> () end
[%%expect.error {|
File "_", line 1, characters 2-66:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [< `A of int & string ] -> unit end
       is not included in
         sig val f : [< `A of int & string ] -> unit end
       Values do not match:
         val f : [< `A of int & string ] -> unit
       is not included in
         val f : [< `A of int & string ] -> unit
       The type [< `A of int & string ] -> unit
       is not compatible with the type [< `A of int & string ] -> unit
       Types for tag `A are incompatible
       File "<phrase_12>", line 1, characters 15-54: Expected declaration
       File "<phrase_12>", line 1, characters 13-14: Actual declaration
|}]


module M : sig val f : [< `A of int ] -> unit end =
  struct let f : [< `A of int & string ] -> unit = fun _ -> () end
[%%expect.error {|
File "_", line 1, characters 2-66:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [< `A of int & string ] -> unit end
       is not included in
         sig val f : [< `A of int ] -> unit end
       Values do not match:
         val f : [< `A of int & string ] -> unit
       is not included in
         val f : [< `A of int ] -> unit
       The type [< `A of int & string ] -> unit
       is not compatible with the type [< `A of int ] -> unit
       Types for tag `A are incompatible
       File "<phrase_13>", line 1, characters 15-45: Expected declaration
       File "<phrase_13>", line 1, characters 13-14: Actual declaration
|}]


module M : sig val f : [< `A ] -> unit end =
  struct let f : [< `A of int & string ] -> unit = fun _ -> () end
[%%expect.error {|
File "_", line 1, characters 2-66:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [< `A of int & string ] -> unit end
       is not included in
         sig val f : [< `A ] -> unit end
       Values do not match:
         val f : [< `A of int & string ] -> unit
       is not included in
         val f : [< `A ] -> unit
       The type [< `A of & int & string ] -> unit
       is not compatible with the type [< `A ] -> unit
       Types for tag `A are incompatible
       File "<phrase_14>", line 1, characters 15-38: Expected declaration
       File "<phrase_14>", line 1, characters 13-14: Actual declaration
|}]


module M : sig val f : [ `A ] -> unit end =
  struct let f : [< `A | `B > `A ] -> unit = fun _ -> () end
[%%expect.type {|
module M : sig val f : [ `A ] -> unit end
|}]


(* Methods can't change privacy. *)

module M : sig class type c = object method private m : int end end =
  struct class type c = object method m : int end end
[%%expect.error {|
File "_", line 1, characters 2-53:
Error: Signature mismatch:
       Modules do not match:
         sig class type c = object method m : int end end
       is not included in
         sig class type c = object method private m : int end end
       Class type declarations do not match:
         class type c = object method m : int end
       does not match
         class type c = object method private m : int end
       The public method m cannot become private
|}]


module M : sig class type c = object method m : int end end =
  struct class type c = object method private m : int end end
[%%expect.error {|
File "_", line 1, characters 2-61:
Error: Signature mismatch:
       Modules do not match:
         sig class type c = object method private m : int end end
       is not included in
         sig class type c = object method m : int end end
       Class type declarations do not match:
         class type c = object method private m : int end
       does not match
         class type c = object method m : int end
       The private method m cannot become public
|}]


module M : sig class c : object method private m : int end end =
  struct class c = object method m = 1 end end
[%%expect.error {|
File "_", line 1, characters 2-46:
Error: Signature mismatch:
       Modules do not match:
         sig class c : object method m : int end end
       is not included in
         sig class c : object method private m : int end end
       Class declarations do not match:
         class c : object method m : int end
       does not match
         class c : object method private m : int end
       The public method m cannot become private
|}]


module M : sig class c : object method m : int end end =
  struct class c = object method private m = 1 end end
[%%expect.error {|
File "_", line 1, characters 2-54:
Error: Signature mismatch:
       Modules do not match:
         sig class c : object method private m : int end end
       is not included in
         sig class c : object method m : int end end
       Class declarations do not match:
         class c : object method private m : int end
       does not match
         class c : object method m : int end
       The private method m cannot become public
|}]


(* Classes can't hide virtual instance variables or change the types of their
   instance variables. *)

module M : sig class virtual c : object end end =
  struct class virtual c = object val virtual x : int end end
[%%expect.error {|
File "_", line 1, characters 2-61:
Error: Signature mismatch:
       Modules do not match:
         sig class virtual c : object val virtual x : int end end
       is not included in
         sig class virtual c : object  end end
       Class declarations do not match:
         class virtual c : object val virtual x : int end
       does not match
         class virtual c : object  end
       The virtual instance variable x cannot be hidden
|}]


module M : sig class c : object val x : int end end =
  struct class c = object val x = "s" end end
[%%expect.error {|
File "_", line 1, characters 2-45:
Error: Signature mismatch:
       Modules do not match:
         sig class c : object val x : string end end
       is not included in
         sig class c : object val x : int end end
       Class declarations do not match:
         class c : object val x : string end
       does not match
         class c : object val x : int end
       The instance variable x has type string but is expected to have type
         int
|}]


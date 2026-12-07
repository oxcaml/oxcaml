(* TEST
 oxpect;
*)

(********************************** Equality **********************************)

module M : sig
  type ('a, 'b) t = 'a * 'b
end = struct
  type ('a, 'b) t = 'a * 'a
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type ('a, 'b) t = 'a * 'a end
       is not included in
         sig type ('a, 'b) t = 'a * 'b end
       Type declarations do not match:
         type ('a, 'b) t = 'a * 'a
       is not included in
         type ('a, 'b) t = 'a * 'b
       The type 'a * 'a is not equal to the type 'a * 'b
       Type 'a is not equal to type 'b
       File "<phrase_0>", line 1, characters 2-27: Expected declaration
       File "<phrase_0>", line 3, characters 2-27: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type ('a, 'b) t = 'a * 'a
end = struct
  type ('a, 'b) t = 'a * 'b
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type ('a, 'b) t = 'a * 'b end
       is not included in
         sig type ('a, 'b) t = 'a * 'a end
       Type declarations do not match:
         type ('a, 'b) t = 'a * 'b
       is not included in
         type ('a, 'b) t = 'a * 'a
       The type 'a * 'b is not equal to the type 'a * 'a
       Type 'b is not equal to type 'a
       File "<phrase_1>", line 1, characters 2-27: Expected declaration
       File "<phrase_1>", line 3, characters 2-27: Actual declaration
|}]
[%%expect.type {|
|}];;

type 'a x
module M: sig
  type ('a,'b,'c) t = ('a * 'b * 'c * 'b * 'a) x
end = struct
  type ('b,'c,'a) t = ('b * 'c * 'a * 'c * 'a) x
end
(* CR reisenberg: The change here is like a change in variants_errors_test.
   Comment over there. *)
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type ('b, 'c, 'a) t = ('b * 'c * 'a * 'c * 'a) x end
       is not included in
         sig type ('a, 'b, 'c) t = ('a * 'b * 'c * 'b * 'a) x end
       Type declarations do not match:
         type ('b, 'c, 'a) t = ('b * 'c * 'a * 'c * 'a) x
       is not included in
         type ('a, 'b, 'c) t = ('a * 'b * 'c * 'b * 'a) x
       The type ('a * 'b * 'c * 'b * 'c) x is not equal to the type
         ('a * 'b * 'c * 'b * 'a) x
       Type 'c is not equal to type 'a
       File "<phrase_3>", line 1, characters 2-48: Expected declaration
       File "<phrase_3>", line 3, characters 2-48: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type t = <m : 'b. 'b * ('b * <m:'c. 'c * 'bar> as 'bar)>
end = struct
  type t = <m : 'a. 'a * ('a * 'foo)> as 'foo
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = < m : 'a. 'a * ('a * 'b) > as 'b end
       is not included in
         sig type t = < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) > end
       Type declarations do not match:
         type t = < m : 'a. 'a * ('a * 'b) > as 'b
       is not included in
         type t = < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) >
       The type < m : 'a. 'a * ('a * 'd) > as 'd is not equal to the type
         < m : 'b. 'b * ('b * < m : 'c. 'c * 'e > as 'e) >
       The method m has type 'a. 'a * ('a * < m : 'a. 'f >) as 'f,
       but the expected method type was 'c. 'c * ('b * < m : 'c. 'g >) as 'g
       The universal variable 'b would escape its scope
       File "<phrase_4>", line 1, characters 2-58: Expected declaration
       File "<phrase_4>", line 3, characters 2-45: Actual declaration
|}]
[%%expect.type {|
|}];;

type s = private < m : int; .. >;;
[%%expect.type {|
|}];;

module M : sig
  type t = s
end = struct
  type t = <m : int>
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = < m : int > end
       is not included in
         sig type t = s end
       Type declarations do not match:
         type t = < m : int >
       is not included in
         type t = s
       The type < m : int > is not equal to the type s
       The second object type has an abstract row, it cannot be closed
       File "<phrase_6>", line 1, characters 2-12: Expected declaration
       File "<phrase_6>", line 3, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = <m : int>
end = struct
  type t = s
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = s end
       is not included in
         sig type t = < m : int > end
       Type declarations do not match:
         type t = s
       is not included in
         type t = < m : int >
       The type s is not equal to the type < m : int >
       The first object type has an abstract row, it cannot be closed
       File "<phrase_7>", line 1, characters 2-20: Expected declaration
       File "<phrase_7>", line 3, characters 2-12: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t =
    | Foo of (int)*float
end = struct
  type t =
    | Foo of (int*int)*float
end;;
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Foo of (int * int) * float end
       is not included in
         sig type t = Foo of int * float end
       Type declarations do not match:
         type t = Foo of (int * int) * float
       is not included in
         type t = Foo of int * float
       Constructors do not match:
         Foo of (int * int) * float
       is not the same as:
         Foo of int * float
       The type int * int is not equal to the type int
       File "<phrase_8>", lines 1-2, characters 2-24: Expected declaration
       File "<phrase_8>", lines 4-5, characters 2-28: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = (int * float)
end = struct
  type t = (int * float * int)
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = int * float * int end
       is not included in
         sig type t = int * float end
       Type declarations do not match:
         type t = int * float * int
       is not included in
         type t = int * float
       The type int * float * int is not equal to the type int * float
       File "<phrase_9>", line 1, characters 2-24: Expected declaration
       File "<phrase_9>", line 3, characters 2-30: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = <n : int; m : float>
end = struct
  type t = <n : int; f : float>
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = < f : float; n : int > end
       is not included in
         sig type t = < m : float; n : int > end
       Type declarations do not match:
         type t = < f : float; n : int >
       is not included in
         type t = < m : float; n : int >
       The type < f : float; n : int > is not equal to the type
         < m : float; n : int >
       The second object type has no method f
       File "<phrase_10>", line 1, characters 2-31: Expected declaration
       File "<phrase_10>", line 3, characters 2-31: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = <n : int; m : float>
end = struct
  type t = <n : int>
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = < n : int > end
       is not included in
         sig type t = < m : float; n : int > end
       Type declarations do not match:
         type t = < n : int >
       is not included in
         type t = < m : float; n : int >
       The type < n : int > is not equal to the type < m : float; n : int >
       The first object type has no method m
       File "<phrase_11>", line 1, characters 2-31: Expected declaration
       File "<phrase_11>", line 3, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}];;

module M4 : sig
  type t = <n : int; m : float * int>
end = struct
  type t = <n : int; m : int>
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = < m : int; n : int > end
       is not included in
         sig type t = < m : float * int; n : int > end
       Type declarations do not match:
         type t = < m : int; n : int >
       is not included in
         type t = < m : float * int; n : int >
       The type < m : int; n : int > is not equal to the type
         < m : float * int; n : int >
       The method m has type int, but the expected method type was
       float * int
       File "<phrase_12>", line 1, characters 2-37: Expected declaration
       File "<phrase_12>", line 3, characters 2-29: Actual declaration
|}]
[%%expect.type {|
|}];;

module M4 : sig
  type t =
    | Foo of [`Foo of string | `Bar of string]
end = struct
  type t =
    | Foo of [`Bar of string]
end;;
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Foo of [ `Bar of string ] end
       is not included in
         sig type t = Foo of [ `Bar of string | `Foo of string ] end
       Type declarations do not match:
         type t = Foo of [ `Bar of string ]
       is not included in
         type t = Foo of [ `Bar of string | `Foo of string ]
       Constructors do not match:
         Foo of [ `Bar of string ]
       is not the same as:
         Foo of [ `Bar of string | `Foo of string ]
       The type [ `Bar of string ] is not equal to the type
         [ `Bar of string | `Foo of string ]
       The first variant type does not allow tag(s) `Foo
       File "<phrase_13>", lines 1-2, characters 2-46: Expected declaration
       File "<phrase_13>", lines 4-5, characters 2-29: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private [`C of int]
end = struct
  type t = private [`C]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [ `C ] end
       is not included in
         sig type t = private [ `C of int ] end
       Type declarations do not match:
         type t = private [ `C ]
       is not included in
         type t = private [ `C of int ]
       The type [ `C ] is not equal to the type [ `C of int ]
       Types for tag `C are incompatible
       File "<phrase_14>", line 1, characters 2-30: Expected declaration
       File "<phrase_14>", line 3, characters 2-23: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private [`C]
end = struct
  type t = private [`C of int]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [ `C of int ] end
       is not included in
         sig type t = private [ `C ] end
       Type declarations do not match:
         type t = private [ `C of int ]
       is not included in
         type t = private [ `C ]
       The type [ `C of int ] is not equal to the type [ `C ]
       Types for tag `C are incompatible
       File "<phrase_15>", line 1, characters 2-23: Expected declaration
       File "<phrase_15>", line 3, characters 2-30: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = [`C of [< `A] | `C of [`A]]
end = struct
  type t = [`C of [< `A | `B] | `C of [`A]]
end;;
[%%expect.type {|
|}];;

module M : sig
  type t = private [> `A of int]
end = struct
  type t = private [`A of int]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [ `A of int ] end
       is not included in
         sig type t = private [> `A of int ] end
       Type declarations do not match:
         type t = private [ `A of int ]
       is not included in
         type t = private [> `A of int ]
       The type [ `A of int ] is not equal to the type [> `A of int ]
       The second variant type is open and the first is not
       File "<phrase_17>", line 1, characters 2-32: Expected declaration
       File "<phrase_17>", line 3, characters 2-30: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private [`A of int]
end = struct
  type t = private [> `A of int]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [> `A of int ] end
       is not included in
         sig type t = private [ `A of int ] end
       Type declarations do not match:
         type t = private [> `A of int ]
       is not included in
         type t = private [ `A of int ]
       The type [> `A of int ] is not equal to the type [ `A of int ]
       The first variant type is open and the second is not
       File "<phrase_18>", line 1, characters 2-30: Expected declaration
       File "<phrase_18>", line 3, characters 2-32: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type 'a t =  [> `A of int | `B of int] as 'a
end = struct
  type 'a t =  [> `A of int] as 'a
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [> `A of int ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [> `A of int | `B of int ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [> `A of int ]
       is not included in
         type 'a t = 'a constraint 'a = [> `A of int | `B of int ]
       Their parameters differ:
       The type [> `A of int ] is not equal to the type
         [> `A of int | `B of int ]
       The first variant type does not allow tag(s) `B
       File "<phrase_19>", line 1, characters 2-46: Expected declaration
       File "<phrase_19>", line 3, characters 2-34: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type 'a t =  [> `A of int] as 'a
end = struct
  type 'a t =  [> `A of int | `C of float] as 'a
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [> `A of int | `C of float ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [> `A of int ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [> `A of int | `C of float ]
       is not included in
         type 'a t = 'a constraint 'a = [> `A of int ]
       Their parameters differ:
       The type [> `A of int | `C of float ] is not equal to the type
         [> `A of int ]
       The second variant type does not allow tag(s) `C
       File "<phrase_20>", line 1, characters 2-34: Expected declaration
       File "<phrase_20>", line 3, characters 2-48: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = [`C of [< `A | `B] | `C of [`A]]
end = struct
  type t = [`C of [< `A] | `C of [`A]]
end;;
[%%expect.type {|
|}];;

module M : sig
  type t = private [< `C]
end = struct
  type t = private [< `C of int&float]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `C of int & float ] end
       is not included in
         sig type t = private [< `C ] end
       Type declarations do not match:
         type t = private [< `C of int & float ]
       is not included in
         type t = private [< `C ]
       Types for tag `C are incompatible
       File "<phrase_22>", line 1, characters 2-25: Expected declaration
       File "<phrase_22>", line 3, characters 2-38: Actual declaration
|}]
[%%expect.type {|
|}];;

(********************************** Moregen ***********************************)

module type T = sig
  type t
end
module Int = struct
  type t = int
end
module type S = sig
  module Choice : T
  val r : Choice.t list ref ref
end
module Force (X : functor () -> S) = struct end
module Choose () = struct
  module Choice =
    (val (module Int : T))
  let r = ref (ref [])
end
[%%expect.error {|
File "_", lines 1-4, characters 0-3:
Error: The type of this module,
       functor () -> sig module Choice : T val r : '_weak1 list ref ref end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
File "_", line 3, characters 6-7:
  The type of this value, '_weak1 list ref ref,
  contains the non-generalizable type variable(s) '_weak1.
|}]
module Ignore = Force(Choose)
[%%expect.error {|
File "_", line 1, characters 16-29:
Error: Modules do not match:
       functor () -> sig module Choice : T val r : '_weak1 list ref ref end
     is not included in functor () -> S
     Modules do not match:
       sig module Choice : T val r : '_weak1 list ref ref end
     is not included in
       S
     Values do not match:
       val r : '_weak1 list ref ref
     is not included in
       val r : Choice.t list ref ref
     The type '_weak1 list ref ref is not compatible with the type
       Choice.t list ref ref
     The type constructor Choice.t would escape its scope
     File "<phrase_25>", line 2, characters 2-31: Expected declaration
     File "<phrase_27>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module O = struct
  module type s
  module M: sig
    val f: (module s) -> unit
  end = struct
    module type s
    let f (module X:s) = ()
  end
end;;
[%%expect.error {|
File "_", lines 4-7, characters 8-5:
Error: Signature mismatch:
       Modules do not match:
         sig module type s val f : (module s) -> unit end
       is not included in
         sig val f : (module s) -> unit end
       Values do not match:
         val f : (module s/1) -> unit
       is not included in
         val f : (module s/2) -> unit
       The type (module s/1) -> unit is not compatible with the type
         (module s/2) -> unit
       Modules do not match: s/1 is not included in s/2
       File "<phrase_29>", line 5, characters 4-17:
         Definition of module type s/1
       File "<phrase_29>", line 1, characters 2-15:
         Definition of module type s/2
       File "<phrase_29>", line 3, characters 4-29: Expected declaration
       File "<phrase_29>", line 6, characters 8-9: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : (<m : 'b. ('b * <m: 'c. 'c * 'bar> as 'bar)>) -> unit
end = struct
  let f (x : <m : 'a. ('a * 'foo)> as 'foo) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : (< m : 'a. 'a * 'b > as 'b) -> unit end
       is not included in
         sig val f : < m : 'b. 'b * < m : 'c. 'c * 'a > as 'a > -> unit end
       Values do not match:
         val f : (< m : 'a. 'a * 'b > as 'b) -> unit
       is not included in
         val f : < m : 'b. 'b * < m : 'c. 'c * 'a > as 'a > -> unit
       The type (< m : 'a. 'a * 'd > as 'd) -> unit
       is not compatible with the type
         < m : 'b. 'b * < m : 'c. 'c * 'e > as 'e > -> unit
       The method m has type 'a. 'a * < m : 'a. 'f > as 'f,
       but the expected method type was 'c. 'c * ('b * < m : 'c. 'g >) as 'g
       The universal variable 'b would escape its scope
       File "<phrase_30>", line 1, characters 2-63: Expected declaration
       File "<phrase_30>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

type s = private < m : int; .. >;;

module M : sig
  val f : s -> s
end = struct
  let f (x : <m : int>) = x
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : < m : int > -> < m : int > end
       is not included in
         sig val f : s -> s end
       Values do not match:
         val f : < m : int > -> < m : int >
       is not included in
         val f : s -> s
       The type < m : int > -> < m : int > is not compatible with the type
         s -> s
       Type < m : int > is not compatible with type s = < m : int; .. >
       The second object type has an abstract row, it cannot be closed
       File "<phrase_32>", line 1, characters 2-16: Expected declaration
       File "<phrase_32>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : 'a -> float
end = struct
  let f : 'b -> int = fun _ -> 0
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'b -> int end
       is not included in
         sig val f : 'a -> float end
       Values do not match:
         val f : 'b -> int
       is not included in
         val f : 'a -> float
       The type 'a -> int is not compatible with the type 'a -> float
       Type int is not compatible with type float
       File "<phrase_33>", line 1, characters 2-21: Expected declaration
       File "<phrase_33>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  val x : 'a list ref
end = struct
  let x = ref []
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val x : '_weak2 list ref end
       is not included in
         sig val x : 'a list ref end
       Values do not match:
         val x : '_weak2 list ref
       is not included in
         val x : 'a list ref
       The type '_weak2 list ref is not compatible with the type 'a list ref
       Type '_weak2 is not compatible with type 'a
       File "<phrase_34>", line 1, characters 2-21: Expected declaration
       File "<phrase_34>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M = struct let r = ref [] end;;
type t;;
module N : sig val r : t list ref end = M;;
[%%expect.error {|
File "_", line 1, characters 40-41:
Error: Signature mismatch:
       Modules do not match:
         sig val r : '_weak3 list ref end
       is not included in
         sig val r : t list ref end
       Values do not match:
         val r : '_weak3 list ref
       is not included in
         val r : t list ref
       The type '_weak3 list ref is not compatible with the type t list ref
       The type constructor t would escape its scope
       File "<phrase_37>", line 1, characters 15-33: Expected declaration
       File "<phrase_35>", line 1, characters 22-23: Actual declaration
|}]
[%%expect.type {|
|}];;

type (_, _) eq = Refl : ('a, 'a) eq;;

module T : sig
  type t
  type s
  val eq : (t, s) eq
end = struct
  type t = int
  type s = int
  let eq = Refl
end;;

module M = struct let r = ref [] end;;

let foo p (e : (T.t, T.s) eq) (x : T.t) (y : T.s) =
  match e with
  | Refl ->
    let z = if p then x else y in
    let module N = struct
      module type S = module type of struct let r = ref [z] end
    end in
    let module O : N.S = M in
    ();;
[%%expect.error {|
File "_", line 7, characters 25-26:
Error: Signature mismatch:
       Modules do not match:
         sig val r : '_weak4 list ref end
       is not included in
         N.S
       Values do not match:
         val r : '_weak4 list ref
       is not included in
         val r : T.t list ref
       The type '_weak4 list ref is not compatible with the type T.t list ref
       This instance of T.t is ambiguous:
       it would escape the scope of its equation
       File "<phrase_41>", line 5, characters 48-49: Expected declaration
       File "<phrase_40>", line 1, characters 22-23: Actual declaration
|}]
[%%expect.type {|
|}];;

module M: sig
  val f : int -> float
end = struct
  let f (x : 'a) = x
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'a end
       is not included in
         sig val f : int -> float end
       Values do not match:
         val f : 'a -> 'a
       is not included in
         val f : int -> float
       The type int -> int is not compatible with the type int -> float
       Type int is not compatible with type float
       File "<phrase_42>", line 1, characters 2-22: Expected declaration
       File "<phrase_42>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M: sig
  val f : (int * float * int) -> (int -> int)
end = struct
  let f (x : (int * int)) = x
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : int * int -> int * int end
       is not included in
         sig val f : int * float * int -> int -> int end
       Values do not match:
         val f : int * int -> int * int
       is not included in
         val f : int * float * int -> int -> int
       The type int * int -> int * int is not compatible with the type
         int * float * int -> int -> int
       Type int * int is not compatible with type int * float * int
       File "<phrase_43>", line 1, characters 2-45: Expected declaration
       File "<phrase_43>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M: sig
  val f : <m : int; n : float> -> <m : int; n : float>
end = struct
  let f (x : <m : int; f : float>) = x
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : < f : float; m : int > -> < f : float; m : int > end
       is not included in
         sig val f : < m : int; n : float > -> < m : int; n : float > end
       Values do not match:
         val f : < f : float; m : int > -> < f : float; m : int >
       is not included in
         val f : < m : int; n : float > -> < m : int; n : float >
       The type < f : float; m : int > -> < f : float; m : int >
       is not compatible with the type
         < m : int; n : float > -> < m : int; n : float >
       The second object type has no method f
       File "<phrase_44>", line 1, characters 2-54: Expected declaration
       File "<phrase_44>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : [`Foo] -> unit
end = struct
  let f (x : [ `Foo | `Bar]) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [ `Bar | `Foo ] -> unit end
       is not included in
         sig val f : [ `Foo ] -> unit end
       Values do not match:
         val f : [ `Bar | `Foo ] -> unit
       is not included in
         val f : [ `Foo ] -> unit
       The type [ `Bar | `Foo ] -> unit is not compatible with the type
         [ `Foo ] -> unit
       The second variant type does not allow tag(s) `Bar
       File "<phrase_45>", line 1, characters 2-24: Expected declaration
       File "<phrase_45>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : [>`Foo] -> unit
end = struct
  let f (x : [< `Foo]) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [< `Foo ] -> unit end
       is not included in
         sig val f : [> `Foo ] -> unit end
       Values do not match:
         val f : [< `Foo ] -> unit
       is not included in
         val f : [> `Foo ] -> unit
       The type [< `Foo ] -> unit is not compatible with the type
         [> `Foo ] -> unit
       The second variant type is open and the first is not
       File "<phrase_46>", line 1, characters 2-25: Expected declaration
       File "<phrase_46>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : [< `Foo | `Bar] -> unit
end = struct
  let f (x : [< `Foo]) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [< `Foo ] -> unit end
       is not included in
         sig val f : [< `Bar | `Foo ] -> unit end
       Values do not match:
         val f : [< `Foo ] -> unit
       is not included in
         val f : [< `Bar | `Foo ] -> unit
       The type [< `Foo ] -> unit is not compatible with the type
         [< `Bar | `Foo ] -> unit
       The first variant type does not allow tag(s) `Bar
       File "<phrase_47>", line 1, characters 2-33: Expected declaration
       File "<phrase_47>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : < m : [< `Foo] > -> unit
end = struct
  let f (x : < m : 'a. [< `Foo] as 'a >) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : < m : 'a. [< `Foo ] as 'a > -> unit end
       is not included in
         sig val f : < m : [< `Foo ] > -> unit end
       Values do not match:
         val f : < m : 'a. [< `Foo ] as 'a > -> unit
       is not included in
         val f : < m : [< `Foo ] > -> unit
       The type < m : 'a. [< `Foo ] as 'a > -> unit
       is not compatible with the type < m : [< `Foo ] > -> unit
       The method m has type 'b. [< `Foo ] as 'b,
       but the expected method type was [< `Foo ]
       File "<phrase_48>", line 1, characters 2-34: Expected declaration
       File "<phrase_48>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : < m : 'a. [< `Foo] as 'a > -> unit
end = struct
  let f (x : < m : [`Foo] >) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : < m : [ `Foo ] > -> unit end
       is not included in
         sig val f : < m : 'a. [< `Foo ] as 'a > -> unit end
       Values do not match:
         val f : < m : [ `Foo ] > -> unit
       is not included in
         val f : < m : 'a. [< `Foo ] as 'a > -> unit
       The type < m : [ `Foo ] > -> unit is not compatible with the type
         < m : 'a. [< `Foo ] as 'a > -> unit
       The method m has type [ `Foo ], but the expected method type was
       'b. [< `Foo ] as 'b
       File "<phrase_49>", line 1, characters 2-44: Expected declaration
       File "<phrase_49>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : [< `C] -> unit
end = struct
  let f (x : [< `C of int&float]) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [< `C of int & float ] -> unit end
       is not included in
         sig val f : [< `C ] -> unit end
       Values do not match:
         val f : [< `C of int & float ] -> unit
       is not included in
         val f : [< `C ] -> unit
       The type [< `C of & int & float ] -> unit
       is not compatible with the type [< `C ] -> unit
       Types for tag `C are incompatible
       File "<phrase_50>", line 1, characters 2-24: Expected declaration
       File "<phrase_50>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : [`Foo] -> unit
end = struct
  let f (x : [`Foo of int]) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [ `Foo of int ] -> unit end
       is not included in
         sig val f : [ `Foo ] -> unit end
       Values do not match:
         val f : [ `Foo of int ] -> unit
       is not included in
         val f : [ `Foo ] -> unit
       The type [ `Foo of int ] -> unit is not compatible with the type
         [ `Foo ] -> unit
       Types for tag `Foo are incompatible
       File "<phrase_51>", line 1, characters 2-24: Expected declaration
       File "<phrase_51>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : [`Foo of int] -> unit
end = struct
  let f (x : [`Foo]) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [ `Foo ] -> unit end
       is not included in
         sig val f : [ `Foo of int ] -> unit end
       Values do not match:
         val f : [ `Foo ] -> unit
       is not included in
         val f : [ `Foo of int ] -> unit
       The type [ `Foo ] -> unit is not compatible with the type
         [ `Foo of int ] -> unit
       Types for tag `Foo are incompatible
       File "<phrase_52>", line 1, characters 2-31: Expected declaration
       File "<phrase_52>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  val f : [< `Foo | `Bar | `Baz] -> unit
end = struct
  let f (x : [< `Foo | `Bar | `Baz]) = ()
end;;
[%%expect.type {|
|}];;

module M : sig
  val f : [< `Foo | `Bar | `Baz] -> unit
end = struct
  let f (x : [> `Foo | `Bar]) = ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [> `Bar | `Foo ] -> unit end
       is not included in
         sig val f : [< `Bar | `Baz | `Foo ] -> unit end
       Values do not match:
         val f : [> `Bar | `Foo ] -> unit
       is not included in
         val f : [< `Bar | `Baz | `Foo ] -> unit
       The type [> `Bar | `Foo ] -> unit is not compatible with the type
         [< `Bar | `Baz | `Foo ] -> unit
       The tag `Foo is guaranteed to be present in the first variant type,
       but not in the second
       File "<phrase_54>", line 1, characters 2-40: Expected declaration
       File "<phrase_54>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

(******************************* Type manifests *******************************)

module M : sig
  type t = private [< `A | `B]
end = struct
  type t = [`C]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = [ `C ] end
       is not included in
         sig type t = private [< `A | `B ] end
       Type declarations do not match:
         type t = [ `C ]
       is not included in
         type t = private [< `A | `B ]
       The constructor C is only present in the second declaration.
       File "<phrase_55>", line 1, characters 2-30: Expected declaration
       File "<phrase_55>", line 3, characters 2-15: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private [< `A | `B]
end = struct
  type t = private [> `A]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [> `A ] end
       is not included in
         sig type t = private [< `A | `B ] end
       Type declarations do not match:
         type t = private [> `A ]
       is not included in
         type t = private [< `A | `B ]
       The second is private and closed, but the first is not closed
       File "<phrase_56>", line 1, characters 2-30: Expected declaration
       File "<phrase_56>", line 3, characters 2-25: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private [< `A | `B > `A]
end = struct
  type t = [`B]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = [ `B ] end
       is not included in
         sig type t = private [< `A | `B > `A ] end
       Type declarations do not match:
         type t = [ `B ]
       is not included in
         type t = private [< `A | `B > `A ]
       The constructor A is only present in the first declaration.
       File "<phrase_57>", line 1, characters 2-35: Expected declaration
       File "<phrase_57>", line 3, characters 2-15: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private [> `A of int]
end = struct
  type t = [`A]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = [ `A ] end
       is not included in
         sig type t = private [> `A of int ] end
       Type declarations do not match:
         type t = [ `A ]
       is not included in
         type t = private [> `A of int ]
       Types for tag `A are incompatible
       File "<phrase_58>", line 1, characters 2-32: Expected declaration
       File "<phrase_58>", line 3, characters 2-15: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
   type t = private [< `A of int]
end = struct
   type t = private [< `A of & int]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `A of & int ] end
       is not included in
         sig type t = private [< `A of int ] end
       Type declarations do not match:
         type t = private [< `A of & int ]
       is not included in
         type t = private [< `A of int ]
       Types for tag `A are incompatible
       File "<phrase_59>", line 1, characters 3-33: Expected declaration
       File "<phrase_59>", line 3, characters 3-35: Actual declaration
|}]
[%%expect.type {|
|}];;


module M : sig
  type t = private [< `A of int]
end = struct
  type t = private [< `A]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `A ] end
       is not included in
         sig type t = private [< `A of int ] end
       Type declarations do not match:
         type t = private [< `A ]
       is not included in
         type t = private [< `A of int ]
       Types for tag `A are incompatible
       File "<phrase_60>", line 1, characters 2-32: Expected declaration
       File "<phrase_60>", line 3, characters 2-25: Actual declaration
|}]
[%%expect.type {|
|}];;


module M : sig
  type t = private [< `A of int & float]
end = struct
  type t = private [< `A]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `A ] end
       is not included in
         sig type t = private [< `A of int & float ] end
       Type declarations do not match:
         type t = private [< `A ]
       is not included in
         type t = private [< `A of int & float ]
       Types for tag `A are incompatible
       File "<phrase_61>", line 1, characters 2-40: Expected declaration
       File "<phrase_61>", line 3, characters 2-25: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private [> `A of int]
end = struct
  type t = [`A of float]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = [ `A of float ] end
       is not included in
         sig type t = private [> `A of int ] end
       Type declarations do not match:
         type t = [ `A of float ]
       is not included in
         type t = private [> `A of int ]
       The type float is not equal to the type int
       File "<phrase_62>", line 1, characters 2-32: Expected declaration
       File "<phrase_62>", line 3, characters 2-24: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private [< `A | `B]
end = struct
  type t = private [`A | `B]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [ `A | `B ] end
       is not included in
         sig type t = private [< `A | `B ] end
       Type declarations do not match:
         type t = private [ `A | `B ]
       is not included in
         type t = private [< `A | `B ]
       The type [ `A | `B ] is not equal to the type [< `A | `B ]
       The tag `B is guaranteed to be present in the first variant type,
       but not in the second
       File "<phrase_63>", line 1, characters 2-30: Expected declaration
       File "<phrase_63>", line 3, characters 2-28: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = [`A | `B]
end = struct
  type t = private [`A | `B]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [ `A | `B ] end
       is not included in
         sig type t = [ `A | `B ] end
       Type declarations do not match:
         type t = private [ `A | `B ]
       is not included in
         type t = [ `A | `B ]
       A private type abbreviation would be revealed.
       File "<phrase_64>", line 1, characters 2-20: Expected declaration
       File "<phrase_64>", line 3, characters 2-28: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private [< `A | `B > `B]
end = struct
  type t = private [< `A | `B]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `A | `B ] end
       is not included in
         sig type t = private [< `A | `B > `B ] end
       Type declarations do not match:
         type t = private [< `A | `B ]
       is not included in
         type t = private [< `A | `B > `B ]
       The tag `B is present in the the second declaration,
       but might not be in the the first
       File "<phrase_65>", line 1, characters 2-35: Expected declaration
       File "<phrase_65>", line 3, characters 2-30: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private <a : int; ..>
end = struct
  type t = <b : int>
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = < b : int > end
       is not included in
         sig type t = private < a : int; .. > end
       Type declarations do not match:
         type t = < b : int >
       is not included in
         type t = private < a : int; .. >
       The implementation is missing the method a
       File "<phrase_66>", line 1, characters 2-32: Expected declaration
       File "<phrase_66>", line 3, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = private <a : float; ..>
end = struct
  type t = <a : int>
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = < a : int > end
       is not included in
         sig type t = private < a : float; .. > end
       Type declarations do not match:
         type t = < a : int >
       is not included in
         type t = private < a : float; .. >
       The type int is not equal to the type float
       Type int is not equal to type float
       File "<phrase_67>", line 1, characters 2-34: Expected declaration
       File "<phrase_67>", line 3, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}];;

type w = private float
type q = private (int * w)
type u = private (int * q)
module M : sig (* Confusing error message :( *)
  type t = private (int * (int * int))
end = struct
  type t = private u
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private u end
       is not included in
         sig type t = private int * (int * int) end
       Type declarations do not match:
         type t = private u
       is not included in
         type t = private int * (int * int)
       The type int * q is not equal to the type int * (int * int)
       Type q is not equal to type int * int
       File "<phrase_71>", line 1, characters 2-38: Expected declaration
       File "<phrase_71>", line 3, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}];;

type w = float
type q = (int * w)
type u = private (int * q)
module M : sig
  type t = private (int * (int * int))
end = struct
  type t = private u
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private u end
       is not included in
         sig type t = private int * (int * int) end
       Type declarations do not match:
         type t = private u
       is not included in
         type t = private int * (int * int)
       The type int * q is not equal to the type int * (int * int)
       Type q = int * w is not equal to type int * int
       Type w = float is not equal to type int
       File "<phrase_75>", line 1, characters 2-38: Expected declaration
       File "<phrase_75>", line 3, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}];;

type s = private int

module M : sig
  type t = private float
end = struct
  type t = private s
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private s end
       is not included in
         sig type t = private float end
       Type declarations do not match:
         type t = private s
       is not included in
         type t = private float
       The type int is not equal to the type float
       File "<phrase_77>", line 1, characters 2-24: Expected declaration
       File "<phrase_77>", line 3, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = A
end = struct
  type t = private A
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private A end
       is not included in
         sig type t = A end
       Type declarations do not match:
         type t = private A
       is not included in
         type t = A
       Private variant constructor(s) would be revealed.
       File "<phrase_78>", line 1, characters 2-12: Expected declaration
       File "<phrase_78>", line 3, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = A | B
end = struct
  type t = private A | B
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private A | B end
       is not included in
         sig type t = A | B end
       Type declarations do not match:
         type t = private A | B
       is not included in
         type t = A | B
       Private variant constructor(s) would be revealed.
       File "<phrase_79>", line 1, characters 2-16: Expected declaration
       File "<phrase_79>", line 3, characters 2-24: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = A of { x : int; y : bool }
end = struct
  type t = private A of { x : int; y : bool }
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private A of { x : int; y : bool; } end
       is not included in
         sig type t = A of { x : int; y : bool; } end
       Type declarations do not match:
         type t = private A of { x : int; y : bool; }
       is not included in
         type t = A of { x : int; y : bool; }
       Private variant constructor(s) would be revealed.
       File "<phrase_80>", line 1, characters 2-37: Expected declaration
       File "<phrase_80>", line 3, characters 2-45: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = { x : int; y : bool }
end = struct
  type t = private { x : int; y : bool }
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private { x : int; y : bool; } end
       is not included in
         sig type t = { x : int; y : bool; } end
       Type declarations do not match:
         type t = private { x : int; y : bool; }
       is not included in
         type t = { x : int; y : bool; }
       A private record constructor would be revealed.
       File "<phrase_81>", line 1, characters 2-32: Expected declaration
       File "<phrase_81>", line 3, characters 2-40: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = A
end = struct
  type t = private A | B
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private A | B end
       is not included in
         sig type t = A end
       Type declarations do not match:
         type t = private A | B
       is not included in
         type t = A
       Private variant constructor(s) would be revealed.
       File "<phrase_82>", line 1, characters 2-12: Expected declaration
       File "<phrase_82>", line 3, characters 2-24: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = A | B
end = struct
  type t = private A
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private A end
       is not included in
         sig type t = A | B end
       Type declarations do not match:
         type t = private A
       is not included in
         type t = A | B
       Private variant constructor(s) would be revealed.
       File "<phrase_83>", line 1, characters 2-16: Expected declaration
       File "<phrase_83>", line 3, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = { x : int }
end = struct
  type t = private { x : int; y : bool }
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private { x : int; y : bool; } end
       is not included in
         sig type t = { x : int; } end
       Type declarations do not match:
         type t = private { x : int; y : bool; }
       is not included in
         type t = { x : int; }
       A private record constructor would be revealed.
       File "<phrase_84>", line 1, characters 2-22: Expected declaration
       File "<phrase_84>", line 3, characters 2-40: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = { x : int; y : bool }
end = struct
  type t = private { x : int }
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private { x : int; } end
       is not included in
         sig type t = { x : int; y : bool; } end
       Type declarations do not match:
         type t = private { x : int; }
       is not included in
         type t = { x : int; y : bool; }
       A private record constructor would be revealed.
       File "<phrase_85>", line 1, characters 2-32: Expected declaration
       File "<phrase_85>", line 3, characters 2-30: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = A | B
end = struct
  type t = private { x : int; y : bool }
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private { x : int; y : bool; } end
       is not included in
         sig type t = A | B end
       Type declarations do not match:
         type t = private { x : int; y : bool; }
       is not included in
         type t = A | B
       The first is a record, but the second is a variant.
       File "<phrase_86>", line 1, characters 2-16: Expected declaration
       File "<phrase_86>", line 3, characters 2-40: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = { x : int; y : bool }
end = struct
  type t = private A | B
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private A | B end
       is not included in
         sig type t = { x : int; y : bool; } end
       Type declarations do not match:
         type t = private A | B
       is not included in
         type t = { x : int; y : bool; }
       The first is a variant, but the second is a record.
       File "<phrase_87>", line 1, characters 2-32: Expected declaration
       File "<phrase_87>", line 3, characters 2-24: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = [`A]
end = struct
  type t = private [> `A | `B]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [> `A | `B ] end
       is not included in
         sig type t = [ `A ] end
       Type declarations do not match:
         type t = private [> `A | `B ]
       is not included in
         type t = [ `A ]
       A private row type would be revealed.
       File "<phrase_88>", line 1, characters 2-15: Expected declaration
       File "<phrase_88>", line 3, characters 2-30: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = [`A]
end = struct
  type t = private [< `A | `B]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `A | `B ] end
       is not included in
         sig type t = [ `A ] end
       Type declarations do not match:
         type t = private [< `A | `B ]
       is not included in
         type t = [ `A ]
       A private row type would be revealed.
       File "<phrase_89>", line 1, characters 2-15: Expected declaration
       File "<phrase_89>", line 3, characters 2-30: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = [`A]
end = struct
  type t = private [< `A | `B > `A]
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `A | `B > `A ] end
       is not included in
         sig type t = [ `A ] end
       Type declarations do not match:
         type t = private [< `A | `B > `A ]
       is not included in
         type t = [ `A ]
       A private row type would be revealed.
       File "<phrase_90>", line 1, characters 2-15: Expected declaration
       File "<phrase_90>", line 3, characters 2-35: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type t = < m : int >
end = struct
  type t = private < m : int; .. >
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private < m : int; .. > end
       is not included in
         sig type t = < m : int > end
       Type declarations do not match:
         type t = private < m : int; .. >
       is not included in
         type t = < m : int >
       A private row type would be revealed.
       File "<phrase_91>", line 1, characters 2-22: Expected declaration
       File "<phrase_91>", line 3, characters 2-34: Actual declaration
|}]
[%%expect.type {|
|}];;


(** Unexpected recursive types *)
module M: sig
  type _ t = A : (<x:'a> as 'a) -> (<y:'b> as 'b) t
end = struct
  type _ t = A : (<x:'a * 'a> as 'a) -> (<y:'b> as 'b) t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type _ t = A : (< x : 'b * 'b > as 'b) -> (< y : 'a > as 'a) t
         end
       is not included in
         sig type _ t = A : (< x : 'b > as 'b) -> (< y : 'a > as 'a) t end
       Type declarations do not match:
         type _ t = A : (< x : 'b * 'b > as 'b) -> (< y : 'a > as 'a) t
       is not included in
         type _ t = A : (< x : 'b > as 'b) -> (< y : 'a > as 'a) t
       Constructors do not match:
         A : (< x : 'b * 'b > as 'b) -> (< y : 'a > as 'a) t
       is not the same as:
         A : (< x : 'b > as 'b) -> (< y : 'a > as 'a) t
       The type < x : 'a * 'a > as 'a is not equal to the type
         < x : 'b > as 'b
       The method x has type < x : 'c > * < x : 'c > as 'c,
       but the expected method type was < x : 'b > as 'b
       File "<phrase_92>", line 1, characters 2-51: Expected declaration
       File "<phrase_92>", line 3, characters 2-56: Actual declaration
|}]
[%%expect.type {|
|}]
module R: sig
  type t = { a: (<x:'a> as 'a) }
end = struct
  type t = { a: (<x:'a * 'a> as 'a) }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { a : < x : 'a * 'a > as 'a; } end
       is not included in
         sig type t = { a : < x : 'a > as 'a; } end
       Type declarations do not match:
         type t = { a : < x : 'a * 'a > as 'a; }
       is not included in
         type t = { a : < x : 'a > as 'a; }
       Fields do not match:
         a : < x : 'a * 'a > as 'a;
       is not the same as:
         a : < x : 'a > as 'a;
       The type < x : 'a * 'a > as 'a is not equal to the type
         < x : 'b > as 'b
       The method x has type < x : 'c > * < x : 'c > as 'c,
       but the expected method type was < x : 'b > as 'b
       File "<phrase_93>", line 1, characters 2-32: Expected declaration
       File "<phrase_93>", line 3, characters 2-37: Actual declaration
|}]
[%%expect.type {|
|}]
type _ ext = ..
module Ext: sig
  type _ ext += A : (<x:'a> as 'a) -> (<y:'b> as 'b) ext
end = struct
  type _ ext  += A : (<x:'a * 'a> as 'a) -> (<y:'b> as 'b) ext
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type _ ext +=
               A : (< x : 'b * 'b > as 'b) -> (< y : 'a > as 'a) ext
         end
       is not included in
         sig
           type _ ext += A : (< x : 'b > as 'b) -> (< y : 'a > as 'a) ext
         end
       Extension declarations do not match:
         type _ ext += A : (< x : 'b * 'b > as 'b) -> (< y : 'a > as 'a) ext
       is not included in
         type _ ext += A : (< x : 'b > as 'b) -> (< y : 'a > as 'a) ext
       Constructors do not match:
         A : (< x : 'b * 'b > as 'b) -> (< y : 'a > as 'a) ext
       is not the same as:
         A : (< x : 'b > as 'b) -> (< y : 'a > as 'a) ext
       The type < x : 'a * 'a > as 'a is not equal to the type
         < x : 'b > as 'b
       The method x has type < x : 'c > * < x : 'c > as 'c,
       but the expected method type was < x : 'b > as 'b
       File "<phrase_95>", line 1, characters 16-56: Expected declaration
       File "<phrase_95>", line 3, characters 17-62: Actual declaration
|}]
[%%expect.type {|
|}]

(********************************** Nested modules ****************************)

(* This test ensures that the error messages for missing bindings
   are printed in a logical order, with "In module N:" mentioned
   in sensible places.
 *)

module M : sig
  module N : sig
    type t
    val x : t
    val y : t
  end
end = struct
  module N = struct
  end
end

[%%expect.error {|
File "_", lines 6-9, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig module N : sig end end
       is not included in
         sig module N : sig type t val x : t val y : t end end
       In module N:
       Modules do not match:
         sig end
       is not included in
         sig type t val x : t val y : t end
       In module N:
       The type t is required but not provided
       File "<phrase_96>", line 2, characters 4-10: Expected declaration
       The value x is required but not provided
       File "<phrase_96>", line 3, characters 4-13: Expected declaration
       The value y is required but not provided
       File "<phrase_96>", line 4, characters 4-13: Expected declaration
|}]
[%%expect.type {|
|}];;


module Eq_label: sig
  type t = int -> int
end = struct
  type t = x:int -> int
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = x:int -> int end
       is not included in
         sig type t = int -> int end
       Type declarations do not match:
         type t = x:int -> int
       is not included in
         type t = int -> int
       The type x:int -> int is not equal to the type int -> int
       The first argument is labeled x,
       but an unlabeled argument was expected
       File "<phrase_97>", line 1, characters 2-21: Expected declaration
       File "<phrase_97>", line 3, characters 2-23: Actual declaration
|}]
[%%expect.type {|
|}]

module Eq_label2: sig
  type t = y:int -> int
end = struct
  type t = x:int -> int
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = x:int -> int end
       is not included in
         sig type t = y:int -> int end
       Type declarations do not match:
         type t = x:int -> int
       is not included in
         type t = y:int -> int
       The type x:int -> int is not equal to the type y:int -> int
       Labels x and y do not match
       File "<phrase_98>", line 1, characters 2-23: Expected declaration
       File "<phrase_98>", line 3, characters 2-23: Actual declaration
|}]
[%%expect.type {|
|}]

module Label1 : sig
  val f: int -> unit
end = struct
  let f ~x = ()
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : x:'a -> unit end
       is not included in
         sig val f : int -> unit end
       Values do not match:
         val f : x:'a -> unit
       is not included in
         val f : int -> unit
       The type x:'a -> unit is not compatible with the type int -> unit
       The first argument is labeled x,
       but an unlabeled argument was expected
       File "<phrase_99>", line 1, characters 2-20: Expected declaration
       File "<phrase_99>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

module Label2 : sig
  val f: int -> unit
end = struct
  let f ?x = ()
end
[%%expect.warn {|
File "_", line 3, characters 9-10:
Warning 16 [unerasable-optional-argument]: this optional argument cannot be erased.
|}]
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a : any). ?x:'a -> unit end
       is not included in
         sig val f : int -> unit end
       Values do not match:
         val f : ('a : any). ?x:'a -> unit
       is not included in
         val f : int -> unit
       The type ?x:'a -> unit is not compatible with the type int -> unit
       The first argument is labeled ?x,
       but an unlabeled argument was expected
       File "<phrase_100>", line 1, characters 2-20: Expected declaration
       File "<phrase_100>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]


module Label3 : sig
  val f: x:int -> unit
end = struct
  let f ?x = ()
end
[%%expect.warn {|
File "_", line 3, characters 9-10:
Warning 16 [unerasable-optional-argument]: this optional argument cannot be erased.
|}]
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a : any). ?x:'a -> unit end
       is not included in
         sig val f : x:int -> unit end
       Values do not match:
         val f : ('a : any). ?x:'a -> unit
       is not included in
         val f : x:int -> unit
       The type ?x:'a -> unit is not compatible with the type x:int -> unit
       The label ?x was expected to not be optional
       File "<phrase_101>", line 1, characters 2-22: Expected declaration
       File "<phrase_101>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]


module Label4 : sig
  val f: ?x:int -> unit
end = struct
  let f ?y = ()
end
[%%expect.warn {|
File "_", line 3, characters 9-10:
Warning 16 [unerasable-optional-argument]: this optional argument cannot be erased.
|}]
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a : any). ?y:'a -> unit end
       is not included in
         sig val f : ?x:int -> unit end
       Values do not match:
         val f : ('a : any). ?y:'a -> unit
       is not included in
         val f : ?x:int -> unit
       The type ?y:'a -> unit is not compatible with the type ?x:int -> unit
       Labels ?y and ?x do not match
       File "<phrase_102>", line 1, characters 2-23: Expected declaration
       File "<phrase_102>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]


module Label5 : sig
  val f: ?x:int -> unit
end = struct
  let f x = ()
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> unit end
       is not included in
         sig val f : ?x:int -> unit end
       Values do not match:
         val f : 'a -> unit
       is not included in
         val f : ?x:int -> unit
       The type 'a -> unit is not compatible with the type ?x:int -> unit
       A label ?x was expected
       File "<phrase_103>", line 1, characters 2-23: Expected declaration
       File "<phrase_103>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

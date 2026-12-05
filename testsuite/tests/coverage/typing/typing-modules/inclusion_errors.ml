(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/inclusion_errors.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a x
module M: sig
  type ('a,'b,'c) t = ('a * 'b * 'c * 'b * 'a) x
end = struct
  type ('b,'c,'a) t = ('b * 'c * 'a * 'c * 'a) x
end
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
       File "<phrase_1>", line 1, characters 2-48: Expected declaration
       File "<phrase_1>", line 3, characters 2-48: Actual declaration
|}]

type s = private < m : int; .. >
;;

module M : sig
  type t = <m : int>
end = struct
  type t = s
end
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
       File "<phrase_3>", line 1, characters 2-20: Expected declaration
       File "<phrase_3>", line 3, characters 2-12: Actual declaration
|}]
;;

module M : sig
  type t = (int * float)
end = struct
  type t = (int * float * int)
end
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
       File "<phrase_4>", line 1, characters 2-24: Expected declaration
       File "<phrase_4>", line 3, characters 2-30: Actual declaration
|}]
;;

module M : sig
  type t = <n : int; m : float>
end = struct
  type t = <n : int>
end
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
       File "<phrase_5>", line 1, characters 2-31: Expected declaration
       File "<phrase_5>", line 3, characters 2-20: Actual declaration
|}]
;;

module M : sig
  type t = private [`A of int]
end = struct
  type t = private [> `A of int]
end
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
       File "<phrase_6>", line 1, characters 2-30: Expected declaration
       File "<phrase_6>", line 3, characters 2-32: Actual declaration
|}]
;;

module M : sig
  type 'a t =  [> `A of int | `B of int] as 'a
end = struct
  type 'a t =  [> `A of int] as 'a
end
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
       File "<phrase_7>", line 1, characters 2-46: Expected declaration
       File "<phrase_7>", line 3, characters 2-34: Actual declaration
|}]
;;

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
     File "<phrase_10>", line 2, characters 2-31: Expected declaration
     File "<phrase_12>", line 3, characters 6-7: Actual declaration
|}]
;;

module O = struct
  module type s
  module M: sig
    val f: (module s) -> unit
  end = struct
    module type s
    let f (module X:s) = ()
  end
end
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
       File "<phrase_14>", line 5, characters 4-17:
         Definition of module type s/1
       File "<phrase_14>", line 1, characters 2-15:
         Definition of module type s/2
       File "<phrase_14>", line 3, characters 4-29: Expected declaration
       File "<phrase_14>", line 6, characters 8-9: Actual declaration
|}]
;;

module M : sig
  val x : 'a list ref
end = struct
  let x = ref []
end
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
       File "<phrase_15>", line 1, characters 2-21: Expected declaration
       File "<phrase_15>", line 3, characters 6-7: Actual declaration
|}]
;;

type (_, _) eq = Refl : ('a, 'a) eq

module T : sig
  type t
  type s
  val eq : (t, s) eq
end = struct
  type t = int
  type s = int
  let eq = Refl
end

module M = struct let r = ref [] end

let foo p (e : (T.t, T.s) eq) (x : T.t) (y : T.s) =
  match e with
  | Refl ->
    let z = if p then x else y in
    let module N = struct
      module type S = module type of struct let r = ref [z] end
    end in
    let module O : N.S = M in
    ()
[%%expect.error {|
File "_", line 7, characters 25-26:
Error: Signature mismatch:
       Modules do not match:
         sig val r : '_weak3 list ref end
       is not included in
         N.S
       Values do not match:
         val r : '_weak3 list ref
       is not included in
         val r : T.t list ref
       The type '_weak3 list ref is not compatible with the type T.t list ref
       This instance of T.t is ambiguous:
       it would escape the scope of its equation
       File "<phrase_19>", line 5, characters 48-49: Expected declaration
       File "<phrase_18>", line 1, characters 22-23: Actual declaration
|}]
;;

module M: sig
  val f : (int * float * int) -> (int -> int)
end = struct
  let f (x : (int * int)) = x
end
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
       File "<phrase_20>", line 1, characters 2-45: Expected declaration
       File "<phrase_20>", line 3, characters 6-7: Actual declaration
|}]
;;

module M: sig
  val f : <m : int; n : float> -> <m : int; n : float>
end = struct
  let f (x : <m : int; f : float>) = x
end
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
       File "<phrase_21>", line 1, characters 2-54: Expected declaration
       File "<phrase_21>", line 3, characters 6-7: Actual declaration
|}]
;;

module M : sig
  val f : [>`Foo] -> unit
end = struct
  let f (x : [< `Foo]) = ()
end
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
       File "<phrase_22>", line 1, characters 2-25: Expected declaration
       File "<phrase_22>", line 3, characters 6-7: Actual declaration
|}]
;;

module M : sig
  val f : [< `Foo | `Bar] -> unit
end = struct
  let f (x : [< `Foo]) = ()
end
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
       File "<phrase_23>", line 1, characters 2-33: Expected declaration
       File "<phrase_23>", line 3, characters 6-7: Actual declaration
|}]
;;

module M : sig
  val f : < m : [< `Foo] > -> unit
end = struct
  let f (x : < m : 'a. [< `Foo] as 'a >) = ()
end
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
       File "<phrase_24>", line 1, characters 2-34: Expected declaration
       File "<phrase_24>", line 3, characters 6-7: Actual declaration
|}]
;;

module M : sig
  val f : [< `Foo | `Bar | `Baz] -> unit
end = struct
  let f (x : [> `Foo | `Bar]) = ()
end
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
       File "<phrase_25>", line 1, characters 2-40: Expected declaration
       File "<phrase_25>", line 3, characters 6-7: Actual declaration
|}]
;;

module M : sig
  type t = private [< `A | `B]
end = struct
  type t = private [> `A]
end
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
       File "<phrase_26>", line 1, characters 2-30: Expected declaration
       File "<phrase_26>", line 3, characters 2-25: Actual declaration
|}]
;;

module M : sig
  type t = private [> `A of int]
end = struct
  type t = [`A]
end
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
       File "<phrase_27>", line 1, characters 2-32: Expected declaration
       File "<phrase_27>", line 3, characters 2-15: Actual declaration
|}]
;;

module M : sig
   type t = private [< `A of int]
end = struct
   type t = private [< `A of & int]
end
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
       File "<phrase_28>", line 1, characters 3-33: Expected declaration
       File "<phrase_28>", line 3, characters 3-35: Actual declaration
|}]
;;

module M : sig
  type t = private [> `A of int]
end = struct
  type t = [`A of float]
end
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
       File "<phrase_29>", line 1, characters 2-32: Expected declaration
       File "<phrase_29>", line 3, characters 2-24: Actual declaration
|}]
;;

module M : sig
  type t = [`A | `B]
end = struct
  type t = private [`A | `B]
end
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
       File "<phrase_30>", line 1, characters 2-20: Expected declaration
       File "<phrase_30>", line 3, characters 2-28: Actual declaration
|}]
;;

module M : sig
  type t = private [< `A | `B > `B]
end = struct
  type t = private [< `A | `B]
end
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
       File "<phrase_31>", line 1, characters 2-35: Expected declaration
       File "<phrase_31>", line 3, characters 2-30: Actual declaration
|}]
;;

module M : sig
  type t = private <a : int; ..>
end = struct
  type t = <b : int>
end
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
       File "<phrase_32>", line 1, characters 2-32: Expected declaration
       File "<phrase_32>", line 3, characters 2-20: Actual declaration
|}]
;;

module M : sig
  type t = private <a : float; ..>
end = struct
  type t = <a : int>
end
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
       File "<phrase_33>", line 1, characters 2-34: Expected declaration
       File "<phrase_33>", line 3, characters 2-20: Actual declaration
|}]
;;

module M : sig
  type t = A | B
end = struct
  type t = private A
end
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
       File "<phrase_34>", line 1, characters 2-16: Expected declaration
       File "<phrase_34>", line 3, characters 2-20: Actual declaration
|}]
;;

module M : sig
  type t = { x : int }
end = struct
  type t = private { x : int; y : bool }
end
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
       File "<phrase_35>", line 1, characters 2-22: Expected declaration
       File "<phrase_35>", line 3, characters 2-40: Actual declaration
|}]
;;

module M : sig
  type t = { x : int; y : bool }
end = struct
  type t = private A | B
end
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
       File "<phrase_36>", line 1, characters 2-32: Expected declaration
       File "<phrase_36>", line 3, characters 2-24: Actual declaration
|}]
;;

module M : sig
  type t = [`A]
end = struct
  type t = private [> `A | `B]
end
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
       File "<phrase_37>", line 1, characters 2-15: Expected declaration
       File "<phrase_37>", line 3, characters 2-30: Actual declaration
|}]
;;

module M : sig
  type t = < m : int >
end = struct
  type t = private < m : int; .. >
end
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
       File "<phrase_38>", line 1, characters 2-22: Expected declaration
       File "<phrase_38>", line 3, characters 2-34: Actual declaration
|}]
;;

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
       File "<phrase_39>", line 1, characters 2-32: Expected declaration
       File "<phrase_39>", line 3, characters 2-37: Actual declaration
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
       File "<phrase_41>", line 1, characters 16-56: Expected declaration
       File "<phrase_41>", line 3, characters 17-62: Actual declaration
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
       File "<phrase_42>", line 1, characters 2-23: Expected declaration
       File "<phrase_42>", line 3, characters 2-23: Actual declaration
|}]

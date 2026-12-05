(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quoted_type_crossing.ml, an expect test. *)

#syntax quotations on

(* Ikinds take a quoted type to cross no modes, while [Jkind] takes [<[int]>]
   to have the kind of [int]. So ikinds reject the kind annotations below
   that [Jkind] accepts, and the errors name the axes that ikinds fail on. *)

(* CR-someday lwhite: Ikinds and [Jkind] should agree on the kind of quoted
   types. The errors of the last two tests, which come from [Jkind], are
   confusing: [Jkind] accepts the kind it rejects. *)

type 'a box2 = { x : 'a }
[%%expect.type {|
type 'a box2 = { x : 'a; }
|}]


module type S = sig
  type t : value mod portable
end
with type t = <[int]> box2
[%%expect.error {|
File "_", lines 1-3, characters 16-26:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = <[int]> box2
       is not included in
         type t : value mod portable
       The mode crossing of the first is not allowed here.
       The inferred kind is not below the required kind along portability.
       File "<phrase_1>", line 1, characters 2-29: Expected declaration
       File "<phrase_1>", line 3, characters 5-26: Actual declaration
|}]


module type S = sig
  type t : value mod portable many
end
with type t = <[int]> box2
[%%expect.error {|
File "_", lines 1-3, characters 16-26:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = <[int]> box2
       is not included in
         type t : value mod many portable
       The mode crossing of the first is not allowed here.
       The inferred kind is not below the required kind along linearity and portability.
       File "<phrase_2>", line 1, characters 2-34: Expected declaration
       File "<phrase_2>", line 3, characters 5-26: Actual declaration
|}]


module type S = sig
  type t : immutable_data
end
with type t = <[int]> box2
[%%expect.error {|
File "_", lines 1-3, characters 16-26:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = <[int]> box2
       is not included in
         type t : immutable_data
       The mode crossing of the first is not allowed here.
       The inferred kind is not below the required kind along linearity,
         contention, portability, yielding, statefulness, and visibility.
       File "<phrase_3>", line 1, characters 2-25: Expected declaration
       File "<phrase_3>", line 3, characters 5-26: Actual declaration
|}]


type u : immutable_data = <[int]> box2
[%%expect.error {|
File "_", line 1, characters 0-38:
Error: The kind of type <[int]> box2 is immutable_data
         because of the definition of box2 at file "<phrase_0>", line 1, characters 0-25.
       But the kind of type <[int]> box2 must be a subkind of immutable_data
         because of the definition of u at file "<phrase_4>", line 1, characters 0-38.
|}]


let f (x : <[int]> box2) = (x : (_ : value mod portable))
[%%expect.error {|
File "_", line 1, characters 28-29:
Error: The value x has type <[int]> box2
       but an expression was expected of type ('a : value mod portable)
       The kind of <[int]> box2 is immutable_data
         because of the definition of box2 at file "<phrase_0>", line 1, characters 0-25.
       But the kind of <[int]> box2 must be a subkind of value mod portable
         because of the annotation on the wildcard _ at file "<phrase_5>", line 1, characters 32-56.
|}]


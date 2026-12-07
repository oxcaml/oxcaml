(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type foo = ..
;;
[%%expect.type {|
|}]

(* Check that abbreviations work *)

type bar = foo = ..
;;
[%%expect.type {|
|}]

type baz = foo = ..
;;
[%%expect.type {|
|}]

type bar += Bar1 of int
;;
[%%expect.type {|
|}]

type baz += Bar2 of int
;;
[%%expect.type {|
|}]

module M = struct type bar += Foo of float end
;;
[%%expect.type {|
|}]

module type S = sig type baz += Foo of float end
;;
[%%expect.type {|
|}]

module M_S = (M : S)
;;
[%%expect.type {|
|}]

(* Abbreviations need to be made open *)

type foo = ..
;;
[%%expect.error {|
Line 1, characters 0-13:
1 | type foo = ..
    ^^^^^^^^^^^^^
Error: Illegal shadowing of included type "foo/2" by "foo/3".
Line 1, characters 0-13:
1 | type foo = ..
    ^^^^^^^^^^^^^
  Type "foo/2" came from this include.
Line 1, characters 12-23:
1 | type bar += Bar1 of int
                ^^^^^^^^^^^
  The extension constructor "Bar1" has no valid type if "foo/2" is shadowed.
|}]
[%%expect.type {|
|}]

type bar = foo
;;
[%%expect.type {|
|}]

type bar += Bar of int
;;
[%%expect.error {|
Line 1, characters 0-22:
1 | type bar += Bar of int
    ^^^^^^^^^^^^^^^^^^^^^^
Error: Type definition "bar" is not extensible
|}]
[%%expect.type {|
|}]

type baz = bar = ..
;;
[%%expect.error {|
Line 1, characters 0-19:
1 | type baz = bar = ..
    ^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "bar"
       The original is abstract, but this is an extensible variant.
|}]
[%%expect.type {|
|}]

(* Abbreviations need to match parameters *)

type 'a foo = ..
;;
[%%expect.type {|
|}]

type ('a, 'b) bar = 'a foo = ..
;;
[%%expect.error {|
Line 1, characters 0-31:
1 | type ('a, 'b) bar = 'a foo = ..
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "'a foo"
       They have different arities.
|}]
[%%expect.type {|
|}]

type ('a, 'b) foo = ..
;;
[%%expect.type {|
|}]

type ('a, 'b) bar = ('a, 'a) foo = ..
;;
[%%expect.error {|
Line 1, characters 0-37:
1 | type ('a, 'b) bar = ('a, 'a) foo = ..
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "('a, 'a) foo/2"
       Their parameters differ:
       The type "'a" is not equal to the type "'b"
|}]
[%%expect.type {|
|}]

(* Check that signatures can hide exstensibility *)

module M = struct type foo = .. end
;;
[%%expect.type {|
|}]

module type S = sig type foo end
;;
[%%expect.type {|
|}]

module M_S = (M : S)
;;
[%%expect.type {|
|}]

type M_S.foo += Foo
;;
[%%expect.error {|
Line 1, characters 0-19:
1 | type M_S.foo += Foo
    ^^^^^^^^^^^^^^^^^^^
Error: Type definition "M_S.foo" is not extensible
|}]
[%%expect.type {|
|}]

(* Check that signatures cannot add extensibility *)

module M = struct type foo end
;;
[%%expect.type {|
|}]

module type S = sig type foo = .. end
;;
[%%expect.type {|
|}]

module M_S = (M : S)
;;
[%%expect.error {|
Line 1, characters 14-15:
1 | module M_S = (M : S)
                  ^
Error: Signature mismatch:
       Modules do not match: sig type foo = M.foo end is not included in S
       Type declarations do not match:
         type foo = M.foo
       is not included in
         type foo = ..
       The first is abstract, but the second is an extensible variant.
|}]
[%%expect.type {|
|}]

(* Check that signatures can make exstensibility private *)

module M = struct type foo = .. end
;;
[%%expect.type {|
|}]

module type S = sig type foo = private .. end
;;
[%%expect.type {|
|}]

module M_S = (M : S)
;;
[%%expect.type {|
|}]

type M_S.foo += Foo
;;
[%%expect.error {|
Line 1, characters 16-19:
1 | type M_S.foo += Foo
                    ^^^
Error: Cannot extend private type definition M_S.foo
|}]
[%%expect.type {|
|}]

(* Check that signatures cannot make private extensibility public *)

module M = struct type foo = private .. end
;;
[%%expect.type {|
|}]

module type S = sig type foo = .. end
;;
[%%expect.type {|
|}]

module M_S = (M : S)
;;
[%%expect.error {|
Line 1, characters 14-15:
1 | module M_S = (M : S)
                  ^
Error: Signature mismatch:
       Modules do not match:
         sig type foo = M.foo = private .. end
       is not included in
         S
       Type declarations do not match:
         type foo = M.foo = private ..
       is not included in
         type foo = ..
       A private extensible variant would be revealed.
|}]
[%%expect.type {|
|}]


(* Check that signatures maintain variances *)

module M = struct type +'a foo = .. type 'a bar = 'a foo = .. end
;;
[%%expect.type {|
|}]

module type S = sig type 'a foo = .. type 'a bar = 'a foo = .. end
;;
[%%expect.type {|
|}]

module M_S = (M : S)
;;
[%%expect.error {|
Line 1, characters 14-15:
1 | module M_S = (M : S)
                  ^
Error: Signature mismatch:
       Modules do not match:
         sig type 'a foo = 'a M.foo = .. type 'a bar = 'a foo = .. end
       is not included in
         S
       Type declarations do not match:
         type 'a foo = 'a M.foo = ..
       is not included in
         type 'a foo = ..
       Their variances do not agree.
|}]
[%%expect.type {|
|}]

(* Exn is an open type *)

type exn2 = exn = ..
;;
[%%expect.type {|
|}]

(* PR#8579 exceptions can be private *)

type exn += private Foobar
let _ = raise Foobar
;;
[%%expect.error {|
Line 2, characters 14-20:
2 | let _ = raise Foobar
                  ^^^^^^
Error: Cannot use private constructor "Foobar" to create values of type "exn"
|}]
[%%expect.type {|
|}]


(* Exhaustiveness *)

type foo = ..
type foo += Foo
let f = function Foo -> ()
;;
[%%expect.warn {|
Line 3, characters 8-26:
3 | let f = function Foo -> ()
            ^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched:
    "*extension*"
    Matching over values of extensible variant types (the *extension* above)
    must include a wild card pattern in order to be exhaustive.
|}]
[%%expect.type {|
|}]

(* More complex exhaustiveness *)

let f = function
  | [Foo] -> 1
  | _::_::_ -> 3
  | [] -> 2
;;
[%%expect.warn {|
Lines 1-4, characters 8-11:
1 | ........function
2 |   | [Foo] -> 1
3 |   | _::_::_ -> 3
4 |   | [] -> 2
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched:
    "*extension*::[]"
    Matching over values of extensible variant types (the *extension* above)
    must include a wild card pattern in order to be exhaustive.
|}]
[%%expect.type {|
|}]


(* PR#7330: exhaustiveness with GADTs *)

type t = ..
type t += IPair : (int * int) -> t ;;
[%%expect.type {|
|}]

let f = function IPair (i, j) -> Format.sprintf "(%d, %d)" i j ;;
[%%expect.warn {|
Line 1, characters 8-62:
1 | let f = function IPair (i, j) -> Format.sprintf "(%d, %d)" i j ;;
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched:
    "*extension*"
    Matching over values of extensible variant types (the *extension* above)
    must include a wild card pattern in order to be exhaustive.
|}]
[%%expect.type {|
|}]

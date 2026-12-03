(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-extensions/open_types.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type foo = ..
;;

(* Check that abbreviations work *)
type bar = foo = ..
;;

type bar += Bar1 of int
;;

type bar = foo
;;

type baz = bar = ..
[%%expect.error {|
File "_", line 1, characters 0-19:
Error: This variant or record definition does not match that of type bar
       The original is abstract, but this is an extensible variant.
|}]
;;

(* Check that signatures cannot make private extensibility public *)
module M = struct type foo = private .. end
;;

module type S = sig type foo = .. end
;;

module M_S = (M : S)
[%%expect.error {|
File "_", line 1, characters 14-15:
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
       File "<phrase_6>", line 1, characters 20-33: Expected declaration
       File "<phrase_5>", line 1, characters 18-39: Actual declaration
|}]
;;

(* Exhaustiveness *)
type foo = ..
[%%expect.error {|
File "_", line 1, characters 0-13:
Error: Illegal shadowing of included type foo/2 by foo/1.
File "_", line 1, characters 0-13:
  Type foo/2 came from this include.
File "_", line 1, characters 12-23:
  The extension constructor Bar1 has no valid type if foo/2 is shadowed.
|}]
type foo += Foo
let f = function Foo -> ()
[%%expect.warn {|
File "_", line 1, characters 8-26:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched:
    *extension*
    Matching over values of extensible variant types (the *extension* above)
    must include a wild card pattern in order to be exhaustive.
|}]
;;

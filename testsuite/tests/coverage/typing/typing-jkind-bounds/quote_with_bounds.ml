(* TEST
   flags = "-no-ikinds -extension runtime_metaprogramming";
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-jkind-bounds/quote_with_bounds.ml, an expect test. *)

#syntax quotations on

(* ['a expr] has a with-bound ['a]: it crosses uniqueness when ['a] does. *)
type t : value mod aliased = int expr
[%%expect.type {|
type t = int expr
|}]


type t : value mod aliased = int ref expr
[%%expect.error {|
File "_", line 1, characters 0-41:
Error: The kind of type int ref expr is value
         because it's the type of a quoted expression.
       But the kind of type int ref expr must be a subkind of 
           value mod aliased
         because of the definition of t at file "<phrase_1>", line 1, characters 0-41.
|}]


(* A quote type in a with-bound is ignored, so the expression of a quoted
   [int ref] crosses uniqueness. *)
(* CR-someday: ikinds reject this, and also [<[int]> expr], while their
   error messages say that the kind is [value mod aliased immutable]. *)
type t : value mod aliased = <[int ref]> expr
[%%expect.type {|
type t = <[int ref]> expr
|}]


(* TEST
 flags = "-extension runtime_metaprogramming -extension comprehensions -extension layout_poly_alpha";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/quotation/build_quotation.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

#syntax quotations on

<[ (~lab:"val", ~lab2:77, 30) ]>;;
;;

<[ [1; 2; 3] ]>;;
;;

<[ [||] ]>;;
;;

<[ `A 42 ]>;;
;;

<[ fun f x y -> f ?a:y ?b:x ]>;;
;;

<[ function | addr_ (Some x) -> x | addr_ None -> 0 ]>;;
;;

<[ function | addr_imm_ (Some x) -> x | addr_imm_ None -> 0 ]>;;
;;

<[ let Some x = Some "foo" in x ]>
[%%expect.warn {|
File "_", line 1, characters 3-31:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: None
|}];;
;;

type rcd = {x: int; y: string}
[%%expect.type {|
type rcd = { x : int; y : string; }
|}]
;;

<[ {x = 42; y = "foo"} ]>
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: Label x used at file "<phrase_9>", line 1, characters 4-5
       cannot be used in this context;
       x is not defined inside a quotation (<[ ... ]>).
Hint: Label x is defined outside any quotations.
|}];;
;;

(* Expressions cannot be stack-allocated *)
stack_ <[ 42 ]>
[%%expect.error {|
File "_", line 1, characters 7-15:
Error: This expression is not an allocation site.
|}];;
;;

<[ let x = borrow_ 42 in x + 1 ]>;;
;;

module Mod = struct
  type t = int
  let mk x = x
end
[%%expect.type {|
module Mod : sig type t = int val mk : 'a -> 'a end
|}]
;;

<[ let poly_ foo x = x in foo ]>
[%%expect.error {|
File "_", line 1, characters 3-22:
Error: Layout polymorphism is not supported inside quoted expressions,
       as seen at file "<phrase_13>", line 1, characters 3-22.
|}];;
;;

<[ let f (o : #cls) = o#meth () in f ]>
[%%expect.warn {|
File "_", line 1, characters 7-8:
Warning 26 [unused-var]: unused variable f.
|}]
[%%expect.error {|
File "_", line 1, characters 14-18:
Error: Using class type annotations
       is not supported inside quoted expressions,
       as seen at file "<phrase_14>", line 1, characters 14-18.
|}];;
;;

<[ Mod.mk 42 ]>
[%%expect.error {|
File "_", line 1, characters 3-6:
Error: Identifier Mod is used at file "<phrase_15>", line 1, characters 3-6,
       inside a quotation (<[ ... ]>);
       it is introduced at file "_none_", line 1, outside any quotations.
|}];;
;;

<[ let o = object method f = 1 end in o#f ]>
[%%expect.warn {|
File "_", line 1, characters 7-8:
Warning 26 [unused-var]: unused variable o.
|}]
[%%expect.error {|
File "_", line 1, characters 11-34:
Error: Object definition using object..end
       is not supported inside quoted expressions,
       as seen at file "<phrase_16>", line 1, characters 11-34.
|}];;
;;

<[ let open struct let foo = 42 end in foo ]>
[%%expect.error {|
File "_", line 1, characters 3-42:
Error: Opening a non-identifier module expression
       is not supported inside quoted expressions,
       as seen at file "<phrase_17>", line 1, characters 3-42.
|}];;

;;

<[ fun (x : < foo: int[@warning "-26"] >) -> x ]>
[%%expect.error {|
File "_", line 1, characters 14-38:
Error: Adding attributes on fields in object types
       is not supported inside quoted expressions,
       as seen at file "<phrase_18>", line 1, characters 14-38.
|}];;

;;

<[ fun (x : [ `Foo of int[@warning "-26"] ]) -> x ]>
[%%expect.error {|
File "_", line 1, characters 14-41:
Error: Adding attributes on tags in polymorphic variant types
       is not supported inside quoted expressions,
       as seen at file "<phrase_19>", line 1, characters 14-41.
|}];;

;;

let x = <[<[42]>]> in <[ fun () -> <[ $($x) ]> ]>;;
;;

(* Bug 2.3: Sequence elements must parenthesize let *)
<[ (let x = 1 in x); 2 ]>
[%%expect.warn {|
File "_", line 1, characters 17-18:
Warning 10 [non-unit-statement]: this expression should have type unit.
|}];;
;;

(* Bug 2.5: Unboxed_field sub-expression must be parenthesized *)
<[ (List.hd [{contents = 42}]).contents ]>;;
;;

(* Jkind annotations inside quotations *)

(* Ptyp_any with jkind annotation: (_ : value) *)
<[ fun (x : (_ : value)) -> x ]>
[%%expect.error {|
File "_", line 1, characters 17-22:
Error: Annotating types with kinds
       is not supported inside quoted expressions,
       as seen at file "<phrase_23>", line 1, characters 17-22.
|}];;
;;

(* Extension constructors/exceptions *)
exception E
[%%expect.type {|
exception E
|}]
;;

<[ raise E ]>;;
;;

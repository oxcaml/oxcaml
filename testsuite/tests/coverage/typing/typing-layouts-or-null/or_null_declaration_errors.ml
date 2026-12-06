(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-or-null/or_null_declaration_errors.ml, an expect test. *)

(* Invalid [@@or_null] declarations. *)

(* An [@@or_null] type has its own representation, so it can't be [@@boxed]
   or [@@unboxed], and it can't be private. *)
type t = A | B of int [@@or_null] [@@boxed]
[%%expect.error {|
File "_", line 1, characters 0-43:
Error: Invalid [@or_null] declaration:
       it must not also use [@@boxed] or [@@unboxed].
|}]


type t = private A | B of int [@@or_null]
[%%expect.error {|
File "_", line 1, characters 0-41:
Error: Invalid [@or_null] declaration:
       private types are not supported with [@@or_null].
|}]


(* It has exactly one null constructor: here, both constructors have a void
   argument, so both are null. *)
type a : void
[%%expect.type {|
type a : void
|}]
type t = A of a | B of a [@@or_null]
[%%expect.error {|
File "_", line 1, characters 0-36:
Error: Invalid [@or_null] declaration:
       it must have exactly one null constructor and one payload constructor.
|}]


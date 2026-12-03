(* TEST
   flat-float-array;
   flags = "-extension runtime_metaprogramming";
   flags += " -w -53";
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-separability/quoted_type_arguments.ml, an expect test. *)
#syntax quotations on

(* As in [abstract_type_arguments.ml], the type variables in the arguments
   of an abstract type must be deeply separable, also under quotations. *)

type 'a abs
[%%expect.type {|
type 'a abs
|}]
type 'a quoted = <[$'a]> expr abs
[%%expect.type {|
type 'a quoted = 'a expr abs
|}]
type e = E : 'a quoted -> e [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-39:
Error: This type cannot be unboxed because
       it might contain both float and non-float values,
       depending on the instantiation of the existential variable 'a.
       You should annotate it with [@@ocaml.boxed].
|}]


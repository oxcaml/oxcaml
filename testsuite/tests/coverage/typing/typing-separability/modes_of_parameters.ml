(* TEST
   flat-float-array;
   flags += " -w -53";
   oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-separability/modes_of_parameters.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* The separability that a type requires of the type variables in its
   definition, as seen through the existential variables that unboxed GADTs
   accept or reject. An abstract type may unbox its parameter in a way that
   depends on every type in it: its parameter must be deeply separable. An
   unboxed type of a type variable is only as separable as the variable. *)

type 'a abs
[%%expect.type {|
type 'a abs
|}]

type e = E : [< `A ] abs -> e [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-41:
Error: This type cannot be unboxed because
       it might contain both float and non-float values,
       depending on the instantiation of an unnamed existential variable.
       You should annotate it with [@@ocaml.boxed].
|}]

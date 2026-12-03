(* TEST
 flags = "-extension-universe alpha";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-untagged-immediate/basics_alpha.ml
   (expect test), with -principal, as the expect tool also runs it: the items of
   it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

(* This file contains typing tests for the layout [untagged_immediate].

   Runtime tests for the type [int#] can be found in the
   [unboxed_int], [alloc], and [test_int_u] tests in this
   directory.  The type [int#] here is used as a convenient example of a
   concrete [untagged_immediate] type in some tests, but its behavior isn't the primary
   purpose of this test. *)

type t_untagged_immediate : untagged_immediate
[%%expect.type {|
type t_untagged_immediate : untagged_immediate
|}]
;;

(**************************************************)
(* Test 6: Can be put at top level of signatures. *)
module type S6_1 = sig val x : t_untagged_immediate end
[%%expect.type {|
module type S6_1 = sig val x : t_untagged_immediate end
|}]

let f6 (m : (module S6_1)) = let module M6 = (val m) in M6.x
[%%expect.type {|
val f6 : (module S6_1) -> t_untagged_immediate
|}]

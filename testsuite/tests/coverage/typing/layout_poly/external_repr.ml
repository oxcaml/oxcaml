(* TEST
   flags = "-extension layout_poly_alpha";
   flags += " -w -53";
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/external_repr.ml, an expect test. *)

(* CR-someday: the type checker fails on an external whose result is a [repr_]
   type, whose layout is a layout variable, instead of reporting an error. *)
(* Moved to external_repr_crash.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

(* Moved to external_repr_crash_unboxed.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

(* Moved to external_repr_crash_unpacked.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

(* Moved to external_repr_crash_unextended.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

external x : (repr_ 'a). 'a = "%opaque" [@@untagged]
[%%expect.error {|
File "_", line 1, characters 13-27:
Error: Don't know how to untag this type. Only int, and
       other immediate types can be untagged.
|}]


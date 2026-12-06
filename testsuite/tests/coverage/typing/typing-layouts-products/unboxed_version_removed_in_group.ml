(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-products/unboxed_version_removed_in_group.ml, an expect test. *)

(* While a recursive group is checked, every record in it has an unboxed
   version. Float records lose theirs once their representation is known,
   so a use of it in the group is an error. *)
type r = { x : float } and u = r#
[%%expect.error {|
File "_", line 1, characters 23-33:
Error: The type r has no unboxed version.
|}]


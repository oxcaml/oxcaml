(* TEST
 flags = "-no-alias-deps";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/no-alias-deps/constraint_on_missing_alias.ml, an expect test. *)

(* A constraint on a submodule of a module alias needs the signature of the
   aliased module, which is missing here. *)
module type S = sig module B = Missing_alias_target end with type B.t = int
[%%expect.warn {|
File "_", line 1, characters 31-51:
Warning 49 [no-cmi-file]: no cmi file was found
  in path for module Missing_alias_target
|}]
[%%expect.error {|
File "_", line 1, characters 16-75:
Error: This is an alias for module Missing_alias_target, which is missing
|}]


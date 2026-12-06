(* TEST
 readonly_files = "package_alias_original.ml package_alias_middle.ml";
 setup-ocamlc.byte-build-env;
 module = "package_alias_original.ml";
 ocamlc.byte;
 module = "package_alias_middle.ml";
 ocamlc.byte;
 script = "rm -f package_alias_original.cmi";
 script;
 flags += " -I ocamlc.byte";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi-3/package_alias_missing_cmi.ml, an expect test. *)



(* [Package_alias_middle.N] and [Package_alias_middle.M] are both aliases of
   [Package_alias_original], whose cmi is missing. The module type [S] can't
   be found, but the paths [N.S] and [M.S] still normalize to the same path
   through the aliases, so the two first-class module types are equal. *)

let f (x : Package_alias_middle.n) : Package_alias_middle.m = x
[%%expect.type {|
val f : Package_alias_middle.n -> Package_alias_middle.m
|}]


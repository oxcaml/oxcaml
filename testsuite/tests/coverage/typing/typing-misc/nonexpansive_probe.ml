(* TEST
 flags = "-i";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/nonexpansive_definitions.ml, an expect test. *)

(* From nonexpansive_definitions.ml (see there): a probe is nonexpansive.
   Typed only (-i), as compiling it fails the Cmm invariants (configure
   --enable-cmm-invariants). *)

let x = ([%probe "p" ()], fun y -> y)

(* TEST
 readonly_files = "unavailable.ml uses_unavailable.ml";
 setup-ocamlopt.opt-build-env;
 module = "unavailable.ml";
 ocamlopt.opt;
 flags = "-no-alias-deps";
 module = "uses_unavailable.ml";
 ocamlopt.opt;
 script = "rm -f unavailable.cmi";
 script;
 flags = "";
 flags += " -I ocamlopt.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi-3/unavailable_declarations.ml, an expect test. *)



(* The types and modules of [Uses_unavailable] refer to [Unavailable], whose
   .cmi file is missing. *)

(* The constraints of a declaration are checked on the expansion of the class
   type [#c], which refers to [Unavailable.t]. *)
type 'a t = 'a constraint 'a = #Uses_unavailable.c
[%%expect.error {|
File "_", line 1, characters 5-7:
Error: The definition of type Unavailable.t is unavailable
|}]


(* An external can use [s] without its definition. *)
(* Moved to unavailable_declarations_external.ml: the test refers to another compilation unit, which oxpect can't link. *)

(* Moved to unavailable_declarations_module.ml: the test refers to another compilation unit, which oxpect can't link. *)


(* TEST
 readonly_files =
   "constrained_params_a.ml constrained_params_missing.ml constrained_params_b.ml";
 setup-ocamlc.opt-build-env;
 module = "constrained_params_a.ml";
 ocamlc.opt;
 module = "constrained_params_missing.ml";
 ocamlc.opt;
 module = "constrained_params_b.ml";
 ocamlc.opt;
 script = "rm -f constrained_params_missing.cmi";
 script;
 flags += " -I ocamlc.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-missing-cmi/constrained_params.ml, an expect test. *)



(* Compiling code that uses a variant and a record whose fields' layouts are
   computed from the arguments of their types, which must satisfy a constraint
   that the compiler can't check: [Constrained_params_missing.t] is [int foo],
   but its .cmi file is missing. The compiler falls back to conservative
   representations. *)
let f (x : Constrained_params_b.v) = x
[%%expect.type {|
val f : Constrained_params_b.v -> Constrained_params_b.v
|}]


let g (x : Constrained_params_b.r) = x
[%%expect.type {|
val g : Constrained_params_b.r -> Constrained_params_b.r
|}]


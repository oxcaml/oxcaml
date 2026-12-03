(* TEST
 readonly_files = "coercion_original.ml coercion_middle.ml";
 setup-ocamlc.byte-build-env;
 module = "coercion_original.ml";
 ocamlc.byte;
 module = "coercion_middle.ml";
 ocamlc.byte;
 script = "rm -f coercion_original.cmi";
 script;
 flags += " -I ocamlc.byte";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi-3/coercion.ml, an expect test. *)



(* Coercing to a type that mentions a type whose definition is unavailable:
   that type is kept as is. *)

let f x = (x :> Coercion_middle.t)
[%%expect.type {|
val f : Coercion_middle.t -> Coercion_middle.t
|}]


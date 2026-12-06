(* TEST
 flags = "-shape-format debugging-shapes -dshape";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/shapes/debugging_shapes.ml. *)

(* With [-shape-format debugging-shapes], the shapes of type declarations
   describe their definitions, here a variant and an extensible type, and an
   extension constructor gets a shape of its own. *)
type t = A of int | B
type e = ..
type e += C of t

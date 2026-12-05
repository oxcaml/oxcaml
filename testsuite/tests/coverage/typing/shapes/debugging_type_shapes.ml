(* TEST
 flags = "-dshape -shape-format debugging-shapes";
 setup-ocamlc.opt-build-env;
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/shapes/debugging_type_shapes.ml. *)

(* With debugging shapes, the shapes of type declarations describe the
   types they refer to, including other types of the environment and their
   unboxed versions. *)

type r = { a : int; b : string }

type s = R of r | U of r#

type t = { x : int; next : t# option }

type w = W of t#

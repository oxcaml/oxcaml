(* TEST
 readonly_files = "with_bounds_a.ml with_bounds_b.ml";
 setup-ocamlc.byte-build-env;
 module = "with_bounds_a.ml";
 ocamlc.byte;
 module = "with_bounds_b.ml";
 ocamlc.byte;
 script = "rm -f with_bounds_a.cmi";
 script;
 flags += " -I ocamlc.byte";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-missing-cmi/with_bounds.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* Normalizing the with-bounds of these types visits [With_bounds_a.t] more
   than once, even though its cmi is missing. *)

type r = { x : With_bounds_b.v; y : With_bounds_b.w }
[%%expect.type {|
type r = { x : With_bounds_b.v; y : With_bounds_b.w; }
|}]

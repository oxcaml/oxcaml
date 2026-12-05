(* TEST
 flags = "-g -gno-upstream-dwarf";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/shapes/parameter_uids.ml. *)

(* With debugging shapes, the parameters of functions that are patterns
   rather than variables get unique identifiers, so that the debugger can
   describe them. *)

let f (x, y) = x + y
let g = function Some x -> x | None -> 0

(* TEST
 flags = " -typing-recovery";
 setup-ocamlc.opt-build-env;
 compile_only = "true";
 ocamlc.opt;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/record_pattern_labels.ml. *)

(* Record patterns are typed in recovery mode too. *)

type t = { a : int; b : string }
let f r = match r with { a; _ } -> a
let g = function { b; _ } -> b

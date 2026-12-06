(* TEST
 flags = "-rectypes -w +16";
 setup-ocamlc.opt-build-env;
 compile_only = "true";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/unerasable_optional_cyclic_result.ml. *)

(* An optional parameter can be erased if a positional parameter follows it
   in the function's type, even when that type is cyclic. *)

let f ?x = (assert false : ('b -> 'b) as 'b)

let g ?x = (assert false : int)

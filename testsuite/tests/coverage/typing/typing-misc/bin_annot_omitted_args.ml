(* TEST_BELOW
(* Blank lines added here to preserve locations. *)



*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/bin_annot_omitted_args.ml. *)

(* Saving the typed tree of applications with omitted arguments in a [.cmt]
   file. *)

let f ?(x = 1) ~y z = x + y + z
let g = f 3
let h = g ~y:2

(* TEST
 flags = "-bin-annot";
 setup-ocamlc.opt-build-env;
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

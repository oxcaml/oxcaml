(* TEST
 flags = " -typing-recovery";
 ocamlc_opt_exit_status = "2";
 setup-ocamlc.opt-build-env;
 compile_only = "true";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/unrecoverable_error.ml. *)

(* With typing recovery, an error that no part of the type checker declares
   recoverable, such as an uninterpreted extension, stops typing: the later
   unbound value isn't reported.
   CR-someday: the unbound value before it, which was recovered from, isn't
   reported either. *)

let w = unbound_before

let x = [%foo]

let y = unbound_after

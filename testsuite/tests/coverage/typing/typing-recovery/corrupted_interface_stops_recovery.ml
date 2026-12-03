(* TEST
   flags = " -typing-recovery";
   setup-ocamlc.opt-build-env;
   src = "corrupted_interface_stops_recovery.ml";
   dst = "corrupted.cmi";
   copy;
   ocamlc_opt_exit_status = "2";
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/corrupted_interface_stops_recovery.ml. *)

(* [corrupted.cmi] is a copy of this file. A corrupted interface is not an
   error that typing recovery can recover from, so it stops type checking. *)
(* CR-someday: the type error on [a], logged before the corrupted interface
   was read, is lost; without -typing-recovery it would be the error
   reported. *)
let a : string = 1
let f (x : Corrupted.t) = x

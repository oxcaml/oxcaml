(* TEST
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "0";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-layouts-addressable/basics.ml (expect test): an item
   of it that reaches code that no other test in stage 1 reaches, compiled with
   ocamlopt.opt, as oxpect can't run it: linking it needs C functions that the
   test doesn't provide. *)

(**** [@unpacked] looks through [addressable] on products ****)

(* Addressability does not change the out-of-block product representation,
   so a made-addressable product can be unpacked into C stub arguments. *)
type tup : (bits32 & bits32) addressable

external ext_unpack_addressable : (tup [@unpacked]) -> int = "foo" "bar"

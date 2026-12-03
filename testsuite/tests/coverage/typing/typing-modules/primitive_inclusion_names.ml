(* TEST
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/primitive_inclusion.ml, an expect test. *)

(* From primitive_inclusion.ml (see there): the error has no location in an item, so oxpect can't record it. *)

module rec M : sig external f : int -> int = "a" end = struct
  external f : int -> int = "b"
end

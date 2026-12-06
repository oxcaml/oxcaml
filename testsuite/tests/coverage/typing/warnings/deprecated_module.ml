(* TEST
 flags = "-w +A";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/warnings/deprecated_module.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, compiled with
   ocamlopt.opt. *)

module M = struct
  type t = int

  let x = 10
end
[@@ocaml.deprecated]

let _ = M.x

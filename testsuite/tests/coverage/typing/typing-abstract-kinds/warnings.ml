(* TEST
 flags = "-w +44+191 -no-ikinds";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-abstract-kinds/warnings.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, compiled
   with ocamlopt.opt. *)

module Shadowing = struct
  kind_ k_shadowed = value
  module M = struct kind_ k_shadowed = float64 end
  open M
  type after : k_shadowed = float#
end

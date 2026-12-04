(* TEST
 readonly_files = "offset.ml pr6726.ml pr7427.ml pr4008.ml";
 setup-ocamlopt.opt-build-env;
 module = "offset.ml";
 ocamlopt.opt;
 module = "pr6726.ml";
 ocamlopt.opt;
 module = "pr7427.ml";
 ocamlopt.opt;
 module = "pr4008.ml";
 ocamlopt.opt;
 module = "main.ml";
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/basic-modules/main.ml: the items of it that reach code
   in typing/ that no other coverage test reaches, compiled with ocamlopt.opt.
   *)

(* PR#6435 *)

module F (M : sig
           type t
           module Set : Set.S with type elt = t
         end) =
struct
 let test set = Printf.printf "%d\n" (M.Set.cardinal set)
end

module M = F (Offset)

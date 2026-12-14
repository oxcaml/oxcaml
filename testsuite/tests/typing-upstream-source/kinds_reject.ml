(* TEST
 readonly_files = "kinds_reject_lib.ml";
 setup-ocamlc.byte-build-env;
 module = "kinds_reject_lib.ml";
 ocamlc.byte;
 flags = "-upstream-source";
 module = "kinds_reject.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Only a definition equal to an existing type may restrict the kinds of its
   parameters. *)

module M : Kinds_reject_lib.S = struct
  type 'a t = 'a array
end

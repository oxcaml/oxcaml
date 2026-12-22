(* TEST
 setup-ocamlc.byte-build-env;
 flags = "-drawlambda -dtlambda -dlambda -stop-after transl -nopervasives ";
 ocamlc_byte_exit_status = "0";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Only the -drawlambda output should be printed, since compilation stops
   before simplification and slambda evaluation. *)

external p : int -> unit = ""
let () = p 1

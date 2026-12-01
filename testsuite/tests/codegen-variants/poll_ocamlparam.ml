(* TEST
 codegen_variant = "+poll";
 variant_available;
 flags = "-disable-poll-insertion";
 set OCAMLPARAM = "_,poll-insertion=1";
 native;
*)

(* poll-insertion=1 in OCAMLPARAM enables poll insertion (the key used to
   be inverted: =1 disabled it).  In the post-underscore part it overrides
   the command line (here an explicit -disable-poll-insertion, which itself
   overrides the -enable-poll-insertion that the selected variant injects),
   so the poll insertion of this binary comes from OCAMLPARAM alone.
   Success is the assertion: ocamltest compiles and links against the
   library tree of a variant with poll insertion, and a unit compiled
   without it would be rejected there by the codegen-fingerprint check. *)

let () = print_endline "poll-insertion ok"

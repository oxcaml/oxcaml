(* TEST
 flags = "-extension layout_poly_alpha";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* This unit has [[@@@static]] after its first item *)

let x = 1

[@@@static]

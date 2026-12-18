(* TEST
 flags = "-extension-universe no_extensions";
 setup-ocamlc.byte-build-env;
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A file cannot turn the quotation syntax on. It can turn it off. *)

#syntax quotations off
let ( $ ) f x = f x

#syntax quotations on

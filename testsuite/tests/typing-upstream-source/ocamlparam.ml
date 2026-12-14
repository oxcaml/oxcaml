(* TEST
 set OCAMLPARAM = "_,upstream-source=1";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The flag can be given through [OCAMLPARAM]. *)

let ( $ ) f x = f x

let puts = Buffer.add_string (Buffer.create 16)

type 'a t = 'a option = None | Some of 'a

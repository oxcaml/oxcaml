(* TEST
 set OCAMLPARAM = "_,extension-universe=upstream";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The universe [upstream] can be set through [OCAMLPARAM]. *)

let ( $ ) f x = f x

let puts = Buffer.add_string (Buffer.create 16)

type 'a t = 'a option = None | Some of 'a

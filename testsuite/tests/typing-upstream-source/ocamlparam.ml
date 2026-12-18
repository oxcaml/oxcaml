(* TEST
 set OCAMLPARAM = "_,disable-all-extensions=1";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The universe [no_extensions] can be set through [OCAMLPARAM]. *)

let ( $ ) f x = f x

let puts = Buffer.add_string (Buffer.create 16)

type 'a t = 'a option = None | Some of 'a

(* TEST
 set OCAMLPARAM = "extension-universe=bogus,_";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A universe that does not exist is reported as other bad values in
   OCAMLPARAM are, and the universe stays what it was. *)

let f (x @ local) = ignore (String.length x)

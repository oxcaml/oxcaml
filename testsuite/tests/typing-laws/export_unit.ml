(* TEST
 flags = "-extension laws -dlaws -stop-after typing";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* [-dlaws] prints the laws of a compiled file that are prepared for testing.
   The export is not implemented yet, so no law is printed. *)

let rev = List.rev
let same_list (xs : int list) ys = xs = ys
law_? rev_rev (xs : int list) : same_list (rev (rev xs)) xs

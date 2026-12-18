(* TEST
 set OCAMLPARAM = "_,upstream-source=1,upstream-source=0";
 flags = "-alert @unsafe_multidomain";
 setup-ocamlc.byte-build-env;
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Clearing the flag turns on again the alerts that the flag turned off. *)

let signal = Sys.signal

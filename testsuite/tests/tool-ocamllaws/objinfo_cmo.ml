(* TEST
 setup-ocamlc.byte-build-env;
 flags = "-extension laws -allow-laws";
 module = "objinfo_cmo.ml";
 ocamlc.byte;
 script = "sh -c '${ocamlrun} ${ocamlsrcdir}/tools/ocamlobjinfo \
   objinfo_cmo.cmo | grep -i laws'";
 script;
 check-program-output;
*)

(* [ocamlobjinfo] reports that a .cmo records laws data. *)

let x = 1

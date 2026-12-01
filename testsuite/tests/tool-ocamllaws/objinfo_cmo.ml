(* TEST
 setup-ocamlc.byte-build-env;
 flags = "-extension laws";
 module = "objinfo_cmo.ml";
 ocamlc.byte;
 script = "sh -c '${ocamlrun} ${ocamlsrcdir}/tools/ocamlobjinfo \
   objinfo_cmo.cmo | grep -i laws'";
 script;
 check-program-output;
*)

(* [ocamlobjinfo] reports that a .cmo records laws data. *)

law_? trivial : 1 = 1

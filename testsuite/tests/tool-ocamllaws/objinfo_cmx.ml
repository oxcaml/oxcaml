(* TEST
 setup-ocamlopt.opt-build-env;
 flags = "-extension laws";
 module = "objinfo_cmx.ml";
 ocamlopt.opt;
 script = "sh -c '${ocamlrun} ${ocamlsrcdir}/tools/ocamlobjinfo \
   objinfo_cmx.cmx | grep -i laws'";
 script;
 check-program-output;
*)

(* [ocamlobjinfo] reports that a .cmx records laws data. *)

law_? trivial : 1 = 1

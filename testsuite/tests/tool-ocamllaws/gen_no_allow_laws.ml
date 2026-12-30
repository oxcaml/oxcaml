(* TEST
 flags = "-extension laws";
 setup-ocamlopt.opt-build-env;
 module = "gen_no_allow_laws.ml";
 ocamlopt.opt;
 exit_status = "2";
 script = "${ocamlrun} ${ocamlsrcdir}/tools/ocamllaws extract \
   -format laws-file gen_no_allow_laws.cmx";
 script;
 check-program-output;
*)

(* With the laws extension but without [-allow-laws], a unit records no laws
   data. *)

module type S = sig
  val x : int
  law_? x_eq : x = x
end

let x = 1

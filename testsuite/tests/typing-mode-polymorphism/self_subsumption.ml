(* TEST
 readonly_files = "self_subsumption_lib.ml";
 setup-ocamlc.byte-build-env;
 flags = "-extension mode_polymorphism_alpha -principal";
 module = "self_subsumption_lib.ml";
 ocamlc.byte;
 flags = "-extension mode_polymorphism_alpha \
   -extension mode_polymorphism_printing -I ocamlc.byte \
   ocamlc.byte/self_subsumption_lib.cmo";
 expect;
*)

let x : int list -> string -> int list = Self_subsumption_lib.f
[%%expect{|
val x : int list -> string -> int list = <fun>
|}]

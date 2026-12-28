(* TEST
 readonly_files = "shadowing_unit.mli";
 setup-ocamlc.byte-build-env;
 flags = "-extension laws -allow-laws";
 module = "shadowing_unit.mli";
 ocamlc.byte;
 flags = "-extension laws -allow-laws -stop-after typing";
 module = "shadowing_unit.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* [shadowing.ml] puts the items of each test into a module. This test covers
   shadowing between the items of a compiled file. The first [f] is 3, each law
   states [f = 4], and the later [f] is 4. The [.mli] lists [f] and the law
   about it, which effectively amounts to the last [f] and last law. *)

let f = 3

(* Rejected: the law is about the first [f], and a test has no path to it. *)

let () = let module Local = struct law_? local : f = 4 end in ()

(* Rejected for the same reason. *)

include struct law_? hidden : f = 4 end

let f = 4

(* Accepted: the law is about the new [f], which is the [f] of the [.mli]. *)

include struct law_? hidden : f = 4 end

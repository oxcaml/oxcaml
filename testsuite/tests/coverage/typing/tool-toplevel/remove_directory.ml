(* TEST
 readonly_files = "rd_loaded.mli rd_not_loaded.mli";
 setup-ocamlc.opt-build-env;
 module = "rd_loaded.mli";
 ocamlc.opt;
 module = "rd_not_loaded.mli";
 ocamlc.opt;
 script = "cp rd_not_loaded.cmi rd-not-a-unit-name.cmi";
 script;
 flags += " -I ocamlc.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-toplevel/remove_directory.ml, an expect test. *)

(* Removing a directory from the load path forgets the modules in it,
   except those that have already been loaded. (Compiled interfaces whose
   names aren't those of compilation units, like [rd-not-a-unit-name.cmi],
   are ignored.) *)


type t = Rd_loaded.t
[%%expect.type {|
type t = Rd_loaded.t
|}]



type t = Rd_loaded.t
[%%expect.type {|
type t = Rd_loaded.t
|}]


type t = Rd_not_loaded.t
[%%expect.type {|
type t = Rd_not_loaded.t
|}]


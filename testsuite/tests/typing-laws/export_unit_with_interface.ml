(* TEST
 readonly_files = "export_unit_with_interface.mli";
 setup-ocamlc.byte-build-env;
 flags = "-extension laws -allow-laws";
 module = "export_unit_with_interface.mli";
 ocamlc.byte;
 flags = "-extension laws -allow-laws -stop-after typing";
 module = "export_unit_with_interface.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The export checks the laws against the [.mli] of the file. It reports all
   laws that fail. *)

type t = int
let to_int (x : t) = x
let hidden (x : int) = x

(* The [.mli] does not list [hidden], so a test cannot refer to it. *)

law_? uses_hidden (x : int) : hidden x = x

(* The [.mli] makes [t] abstract, so the law does not type check outside. *)

law_? abstract (x : t) : to_int x = x

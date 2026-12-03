(* TEST
 readonly_files = "or_null_fuel_cmi_defs.ml";
 setup-ocamlopt.opt-build-env;
 module = "or_null_fuel_cmi_defs.ml";
 ocamlopt.opt;
 flags += " -I ocamlopt.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-or-null/or_null_fuel_cmi.ml, an expect test. *)



(* Normalizing the kind of [Or_null_fuel_cmi_defs.t] runs out of fuel, and
   [u]'s kind inherits that from its payload. [u]'s payload is under
   modalities that cross every axis, so [u]'s kind still normalizes to a
   best kind, which crosses every axis like [null]; it is saved in the cmi
   and read back here. *)

type check : value_or_null mod global portable contended many
  = Or_null_fuel_cmi_defs.u
[%%expect.type {|
type check = Or_null_fuel_cmi_defs.u
|}]


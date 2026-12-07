(* TEST
 readonly_files =
   "short_paths_lib__Inner.ml short_paths_lib.ml short_paths_provider.ml";
 setup-ocamlc.byte-build-env;
 module = "short_paths_lib__Inner.ml";
 ocamlc.byte;
 module = "short_paths_lib.ml";
 ocamlc.byte;
 module = "short_paths_provider.ml";
 ocamlc.byte;
 flags += "-short-paths -I ocamlc.byte ocamlc.byte/short_paths_lib__Inner.cmo \
   ocamlc.byte/short_paths_lib.cmo ocamlc.byte/short_paths_provider.cmo";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module My_inner = Short_paths_lib.Inner
[%%expect.type {|
module My_inner = Short_paths_lib.Inner
|}]

let f = Short_paths_provider.f
[%%expect.type {|
val f : Short_paths_lib.Inner.t option -> unit
|}]

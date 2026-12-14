(* TEST
 readonly_files = "paths_units_a.ml paths_units_b.ml";
 setup-ocamlc.byte-build-env;
 module = "paths_units_a.ml paths_units_b.ml";
 ocamlc.byte;
 flags = "-extension laws";
 expect;
*)

#directory "ocamlc.byte";;

(* Value identity through [include] is preserved across compilation units,
   even when those units are compiled without [-extension laws]:
   [Paths_units_b] includes [Paths_units_a], so [Paths_units_b.x] is
   [Paths_units_a.x]. *)

module Through_unit : sig
  law_? zero : Paths_units_a.x = 0
end = struct
  law_? zero : Paths_units_b.x = 0
end
[%%expect {|
module Through_unit : sig law_? zero : Paths_units_a.x = (0) end
|}]

(* TEST
 readonly_files = "modality_alias_lib.mli modality_alias_lib.ml \
   modality_alias_crash.mli modality_alias_np_lib.mli \
   modality_alias_np_lib.ml modality_alias_reject.mli \
   modality_alias_reject.ml";
 flags += "-extension mode_alpha";
 setup-ocamlc.byte-build-env;
 module = "modality_alias_lib.mli";
 ocamlc.byte;
 module = "modality_alias_lib.ml";
 ocamlc.byte;
 module = "modality_alias_crash.mli";
 ocamlc.byte;
 module = "modality_alias_crash.ml";
 ocamlc.byte;
 module = "modality_alias_np_lib.mli";
 ocamlc.byte;
 module = "modality_alias_np_lib.ml";
 ocamlc.byte;
 module = "modality_alias_reject.mli";
 ocamlc.byte;
 module = "modality_alias_reject.ml";
 ocamlc.byte;
*)

(* Regression test: checking this unit against its interface used to crash
   with [Invalid_argument "submode_exn"] raised from
   [Includecore.child_modes_with_modalities]. Ingredients (all required):
   - the interface has default modality [@@ portable];
   - a module ([Outer]) whose implementation contains an alias to a module
     from another (nonportable) compilation unit ([Inner =
     Modality_alias_lib]);
   - a module alias to [Outer] ([Outer_alias]) declared in both the
     implementation and the interface, so the interface keeps the portable
     modality on the alias declaration.

   The portability claim is checked structurally. [Inner] is an alias to a
   module from another compilation unit: it carries no modality and is not a
   runtime component of [Outer], so [Outer] crosses portability whatever the
   library contains. Both this unit and [modality_alias_reject.ml] (whose
   library contains a function) are accepted; using the library's nonportable
   values through [Inner] is checked where they are used. *)

module Outer = struct
  module Inner = Modality_alias_lib
end

module Outer_alias = Outer

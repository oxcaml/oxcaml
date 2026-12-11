(* TEST
 readonly_files = "persistent_alias_lib.mli persistent_alias_lib.ml \
   persistent_alias_bad.ml";
 flags += "-extension mode_alpha";
 setup-ocamlc.byte-build-env;
 module = "persistent_alias_lib.mli";
 ocamlc.byte;
 module = "persistent_alias_lib.ml";
 ocamlc.byte;
 module = "persistent_alias.ml";
 ocamlc.byte;
 module = "persistent_alias_bad.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* An absent alias to a module from another compilation unit has no mode of
   its own and doesn't close over its target: aliasing a nonportable library
   inside a portable function is fine, as long as only portable (or crossing)
   values are used through the alias. *)

let (ok_crossing @ portable) () =
  let module N = struct module L = Persistent_alias_lib end in
  N.L.x

let (ok_open @ portable) () =
  let open struct module L = Persistent_alias_lib end in
  L.x

(* The default modality of a signature doesn't apply to such aliases. *)
module type S = sig @@ portable
  module L = Persistent_alias_lib
end

module M : S = struct
  module L = Persistent_alias_lib
end

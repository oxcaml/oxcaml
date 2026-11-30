(* TEST
 readonly_files = "enable_stubs.c pp_poly_lib.mli pp_poly_lib.ml";
 probes;
 arch_amd64;
 linux;
 setup-ocamlopt.byte-build-env;
 (* [-nocwd] is needed because [-Ix .] doesn't override the implicit [-I .]. *)
 flags = "-extension layout_poly_alpha -nocwd -Ix .";
 module = "pp_poly_lib.mli";
 ocamlopt.byte;
 module = "pp_poly_lib.ml";
 ocamlopt.byte;
 module = "poly.ml";
 ocamlopt.byte;
 unset module;
 program = "${test_build_directory}/poly.exe";
 all_modules = "enable_stubs.c pp_poly_lib.cmx poly.cmx";
 ocamlopt.byte;
 run;
 check-program-output;
*)

(* Instances of a layout-polymorphic function in another compilation unit
   count in the defining unit's array. *)

external enable_probe : string -> unit = "test_enable_probe"

let read counts = Array.to_list (Obj.magic_uncontended counts : int array)

let () =
  enable_probe "poly";
  ignore (Pp_poly_lib.hit 1 : int);
  let (_ : float#) = Pp_poly_lib.hit #1.0 in
  Printf.printf "[%s]\n"
    (String.concat "; " (List.map Int.to_string (read (Pp_poly_lib.counts ()))))

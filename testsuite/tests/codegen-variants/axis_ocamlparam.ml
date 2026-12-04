(* TEST
 split [
 | axis = "fp"; off = "-no-frame-pointers"; key = "frame-pointers";
 | axis = "sc"; off = "-no-stack-checks"; key = "stack-checks";
 | axis = "asan"; off = "-no-asan"; key = "asan";
 | axis = "poll"; off = "-disable-poll-insertion"; key = "poll-insertion";
 ]
 codegen_variant = "+${axis}";
 variant_available;
 compiler_directory_suffix = ".${axis}";
 flags = "${off}";
 set OCAMLPARAM = "_,${key}=1";
 arguments = "${axis}";
 native;
*)

(* The key of an axis in the part of OCAMLPARAM that follows the underscore
   overrides the command line: here the flag that turns the axis off, which
   itself overrides the flags of the selected variant, so the setting of
   the axis in this program comes from OCAMLPARAM alone.  Success is the
   assertion: ocamltest compiles and links against the library tree of a
   variant that has the axis, and a unit compiled without it would be
   rejected there by the check of the codegen fingerprint.  Each
   alternative does this for one axis; poll-insertion=1 enables poll
   insertion (the key used to be inverted: =1 disabled it).  For frame
   pointers, the program also says what it was compiled with. *)

external frame_pointers : bool = "%frame_pointers"

let () =
  if String.equal Sys.argv.(1) "fp" && not frame_pointers
  then print_endline "compiled without frame pointers";
  print_endline "the axis is on"

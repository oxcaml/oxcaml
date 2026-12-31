(* TEST
 arch_amd64;
 linux;
 no-address-sanitizer;
 native-compiler;
 setup-ocamlopt.opt-build-env;
 flags = "-omit-leaf-frame-pointers";
 flags += " -save-ir-after linearization -stop-after linearization";
 ocamlopt.opt;
 script = "touch empty.ml";
 script;
 flags = "-omit-leaf-frame-pointers";
 flags += " -S start_from_emit_conditional_tailcall.cmir-linear";
 module = "empty.ml";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
 script = "grep '^[[:space:]]*j[^m].*callee' \
           start_from_emit_conditional_tailcall.s";
 script;
 flags = "";
 module = "";
 all_modules = "start_from_emit_conditional_tailcall.cmx";
 ocamlopt.opt;
 run;
*)

(* The conditional tail call to [callee] survives a save/reload round trip of
   the Linear IR.  The first compilation stops before emission, so the assembly
   and the object file can only come from the reloaded IR. *)
let[@inline never] callee x = Sys.opaque_identity x + 1

let[@inline never] f x = if x >= 0 then x else callee x

let () =
  assert (f (Sys.opaque_identity 3) = 3);
  assert (f (Sys.opaque_identity (-3)) = -2)

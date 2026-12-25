(* TEST
 flambda2;
 readonly_files = "retargeted_direct_call_lib.ml";
 setup-ocamlopt.byte-build-env;
 flags = "-O3 -flambda2-join-points -flambda2-expert-max-unboxing-depth 0 \
          -no-flambda2-match-in-match";
 module = "retargeted_direct_call_lib.ml";
 ocamlopt.byte;
 flags = "-no-flambda2-join-points -flambda2-expert-max-unboxing-depth 0 \
          -no-flambda2-match-in-match -flambda2-reaper -reaper-debug-flags=nostamps";
 module = "retargeted_direct_call.ml";
 ocamlopt.byte with dump-simplify, dump-reaper;
 check-fexpr-dump;
 flags = "";
 module = "";
 program = "${test_build_directory}/retargeted_direct_call.exe";
 all_modules = "retargeted_direct_call_lib.cmx retargeted_direct_call.cmx";
 ocamlopt.byte;
 run;
 check-program-output;
*)

module L = Retargeted_direct_call_lib

let[@inline never] run1 z =
  let[@inline never] two x = #(x, x) in
  let[@inline never] id1 x = x in
  let[@inline never] id2 x = x in
  let jb = L.I2 two in
  (* Give two identity functions, opaque to simplify, to [L.c]
     so that the reaper knows [i] in [L.c] is always [jb].
     We then have a direct call to a callee incompatible with
     the previous callee, which used to crash the reaper. *)
  L.c1 false (Sys.opaque_identity true) z jb id1 id2

let[@inline never] run2 z =
  let[@inline never] two x = x in
  let[@inline never] id1 x = x in
  let[@inline never] id2 x = x in
  let jb = L.J2 two in
  (* Give two identity functions, opaque to simplify, to [L.c]
     so that the reaper knows [i] in [L.c] is always [jb].
     We then have a direct call to a callee incompatible with
     the previous callee, which used to crash the reaper. *)
  L.c2 false (Sys.opaque_identity true) z jb id1 id2


let () =
  print_int (run1 4);
  print_int (run2 4);
  print_newline ()

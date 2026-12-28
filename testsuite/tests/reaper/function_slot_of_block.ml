(* TEST
 flambda2;
 readonly_files = "function_slot_of_block_lib.ml";
 setup-ocamlopt.byte-build-env;
 flags = "-O3 -flambda2-join-points -flambda2-expert-max-unboxing-depth 0 \
          -no-flambda2-match-in-match";
 module = "function_slot_of_block_lib.ml";
 ocamlopt.byte;
 flags = "-no-flambda2-join-points -flambda2-expert-max-unboxing-depth 0 \
          -no-flambda2-match-in-match -flambda2-reaper -reaper-debug-flags=nostamps";
 module = "function_slot_of_block.ml";
 ocamlopt.byte with dump-simplify, dump-reaper;
 check-fexpr-dump;
 flags = "";
 module = "";
 program = "${test_build_directory}/function_slot_of_block.exe";
 all_modules = "function_slot_of_block_lib.cmx function_slot_of_block.cmx";
 ocamlopt.byte;
 run;
 check-program-output;
*)

module L = Function_slot_of_block_lib

let[@inline never] run z =
  let[@inline never] id1 x = x in
  let[@inline never] id2 x = x in
  let jb = L.I2 (L.Box (L.Box z)) in
  (* Give two identity functions, opaque to simplify, to [L.c]
     so that the reaper knows [i] in [L.c] is always [b]. We then
     have the pattern [block_field (project_function_slot (alloc _)))]
     which used to crash the reaper when trying to unbox the allocation. *)
  L.c false (Sys.opaque_identity true) z jb id1 id2

let () =
  print_int (run 4);
  print_newline ()

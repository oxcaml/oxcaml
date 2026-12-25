(* TEST
 arch_amd64;
 linux;
 setup-ocamlopt.opt-build-env;
 script = "mkdir tmp";
 script;
 set TMPDIR = "${test_build_directory}/tmp";
 compiler_output2 = "compiler-output.raw";
 ocamlopt_opt_exit_status = "2";
 flags = "-dissector -runtime-variant nosuch";
 ocamlopt.opt;
 script = "grep 'Cannot find file libasmrunnosuch' compiler-output.raw";
 script;
 script = "rmdir tmp";
 script;
 script = "mkdir tmp";
 script;
 flags = "-dissector -nodynlink";
 ocamlopt.opt;
 script = "grep 'dissector is incompatible with -nodynlink' compiler-output.raw";
 script;
 script = "rmdir tmp";
 script;
*)

(* A link with -dissector that fails before the C linker runs leaves nothing
   in the directory for temporary files: rmdir fails on a directory that is
   not empty. The first link fails because there is no runtime library for
   the requested variant, the second inside the dissector pass itself. *)
let () = print_endline "not linked"

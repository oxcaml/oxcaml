(* TEST
 setup-ocamlc.byte-build-env;
 script = "awk -v out=large_manifest.txt 'BEGIN { for (i=0; i<100000; i++) print > out }'";
 script;
 set MANIFEST_FILES_ROOT = "${test_build_directory}";
 ocamlrunparam += ",l=65536";
 flags = "-I-manifest large_manifest.txt";
 compile_only = "true";
 ocamlc.byte;
*)

(* The manifest that the script makes has 100,000 lines, all empty. The
   compiler must read it without using stack for each line: it runs here as
   bytecode with a stack of 65,536 words, which it would overflow otherwise. *)
let x = 1

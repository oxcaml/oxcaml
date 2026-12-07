(* TEST
 readonly_files = "link_code_errors_a.ml link_code_errors_a2.ml \
   link_code_errors_b.ml link_code_errors.sh";
 flambda2;
 setup-ocamlopt.jsir-wasm-build-env;
 flags = "-O3 -link-jsir";
 module = "link_code_errors_a.ml";
 ocamlopt.jsir-wasm;
 module = "link_code_errors_b.ml";
 ocamlopt.jsir-wasm;
 module = "link_code_errors.ml";
 ocamlopt.jsir-wasm;
 script = "sh ${test_source_directory}/link_code_errors.sh \
   ${test_build_directory} ${ocamlsrcdir}";
 script;
 program = "${test_build_directory}/link_code_errors.js";
 run-wasm;
 check-program-output;
*)

(* Test [-link-jsir] resolution of [External_code] references for
   [wasm_of_ocaml]: [link_code_errors.sh] links and runs this program, then
   replaces [Link_code_errors_a]'s JSIR with a version that does not export
   the code referenced by [Link_code_errors_b] and checks the linker error. *)

let () = Printf.printf "%d\n" (Link_code_errors_b.f 1)

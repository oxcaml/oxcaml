(* TEST
 flags = "-I +compiler-libs -I +unix -I +dynlink -I +ocaml-jit -linkall";
 libraries = "unix dynlink ocamlcommon ocamlfrontend ocamloptcomp";
 libraries += " ocamlopttoplevel jit";
 not-macos;
 split [
 | codegen_variant = "base";
 | codegen_variant = "fp";
 | codegen_variant = "sc";
 | codegen_variant = "fp-sc";
 | codegen_variant = "poll";
 | codegen_variant = "asan-fp";
 | codegen_variant = "fp-poll";
 | codegen_variant = "poll-sc";
 | codegen_variant = "fp-poll-sc";
 | codegen_variant = "asan-fp-poll";
 ]
 variant_available;
 file = "${stdlib}/ocaml-jit";
 file-exists;
 arguments = "${codegen_variant}";
 compiler_directory_suffix = ".${codegen_variant}";
 native;
*)

(* As installed_native_toplevel.ml, with the phrases compiled by the JIT of
   the program's codegen variant instead of the assembler and the linker.

   Not run on macOS: on arm64 there, the JIT misplaces a pointer from the
   static data of a phrase to data of the phrase that has no global symbol
   (here, the Printf format): it points to the preceding global symbol
   instead, whatever the variant. Evaluation through eval, which also uses
   the JIT, works there. *)

let () =
  Clflags.set_target Clflags.Target.Native;
  Clflags.Opt_flag_handler.set Oxcaml_flags.opt_flag_handler;
  let host_variant = Codegen_variant.to_string Opttoploop.host_variant in
  if not (String.equal host_variant Sys.argv.(1))
  then
    Printf.printf "a program built for %s has host variant %s\n" Sys.argv.(1)
      host_variant;
  Jit.init_top ();
  Opttoploop.initialize_toplevel_env ();
  let phrases =
    !Opttoploop.parse_use_file
      (Lexing.from_string
         "let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2);;\n\
          let () = Printf.printf \"fib 20 = %d\\n%!\" (fib 20);;")
  in
  List.iter
    (fun phrase ->
      if not (Opttoploop.execute_phrase false Format.std_formatter phrase)
      then print_endline "the phrase failed")
    phrases

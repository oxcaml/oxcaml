(* TEST
 set OCAMLLIB = "${ocamlsrcdir}/stdlib";
 readonly_files = "link_guard_main.c link_guard_front.c link_guard_caller.c";
 guard = "sh ${test_source_directory}/link_guard.sh";
 two_runtimes = "${test_source_directory}/link_guard.two_runtimes.reference";
 cc_link = "${mkexe} -I${runtime}";
 mixed = "link_guard_front.c camlcode.${objext} other.${libext} \
   link_guard_caller.c own.${libext} ${nativecc_libs} -o mixed.exe";
 linux;
 no-tsan;
 {
   codegen_variant = "+fp -asan";
   variant_available;
   codegen_variant = "-fp -asan";
   variant_available;
   compiler_directory_suffix = ".fp";
   setup-ocamlopt.byte-build-env;
   script = "${guard} runtime ${stdlib} other.${libext}";
   script;
   codegen_variant = "+fp -asan";
   setup-ocamlopt.byte-build-env;
   script = "${guard} runtime ${stdlib} own.${libext}";
   script;
   script = "${guard} shared-runtime ${stdlib} own.so";
   script;
   flags = "-output-obj";
   program = "camlcode.${objext}";
   ocamlopt.byte;
   output = "refusal.output";
   reference = "${two_runtimes}";
   script = "${guard} refuse camlcode.${objext} ${cc_link} ${mixed}";
   script;
   check-program-output;
   script = "${guard} refuse camlcode.${objext} ${cc_link} \
     -Wl,--gc-sections ${mixed}";
   script;
   check-program-output;
   script = "${cc_link} link_guard_main.c camlcode.${objext} ./own.so \
     ${nativecc_libs} -o own-shared.exe";
   script;
   program = "./own-shared.exe";
   output = "own.output";
   reference = "${test_source_directory}/link_guard_two_runtimes.reference";
   run;
   check-program-output;
 }{
   codegen_variant = "+sc -asan";
   variant_available;
   codegen_variant = "-sc -asan";
   variant_available;
   compiler_directory_suffix = ".sc";
   setup-ocamlopt.byte-build-env;
   script = "${guard} runtime ${stdlib} other.${libext}";
   script;
   codegen_variant = "+sc -asan";
   setup-ocamlopt.byte-build-env;
   script = "${guard} runtime ${stdlib} own.${libext}";
   script;
   script = "${guard} shared-runtime ${stdlib} own.so";
   script;
   flags = "-output-obj";
   program = "camlcode.${objext}";
   ocamlopt.byte;
   output = "refusal.output";
   reference = "${two_runtimes}";
   script = "${guard} refuse camlcode.${objext} ${cc_link} ${mixed}";
   script;
   check-program-output;
   script = "${guard} refuse camlcode.${objext} ${cc_link} \
     -Wl,--gc-sections ${mixed}";
   script;
   check-program-output;
   script = "${cc_link} link_guard_main.c camlcode.${objext} ./own.so \
     ${nativecc_libs} -o own-shared.exe";
   script;
   program = "./own-shared.exe";
   output = "own.output";
   reference = "${test_source_directory}/link_guard_two_runtimes.reference";
   run;
   check-program-output;
 }
*)

(* A link that names the runtimes of two codegen variants.

   With static libraries, the linker takes each object file of the runtime
   from the first library that has what is undefined when it reads it. In
   the first link below it reads the runtime of the other variant when the
   OCaml code is there but nothing calls caml_startup yet, and the runtime
   of the code's variant after the C file that does: the stack switching
   code would come from the first and the startup code from the second.
   Every object file of a runtime refers to the guard of its own variant,
   which is defined in an object file of its own, next to a symbol that
   has the same name in every variant: the link takes that object file
   from both libraries and fails on two definitions of the symbol, also
   when the linker discards the sections that nothing refers to. The
   same program linked with the shared runtime of its variant alone runs.

   The variants have no AddressSanitizer: a C link that this test writes
   would need the sanitizer's own flags and runtime, which is not what it
   is about. *)

let rec sum n acc = if n = 0 then acc else sum (n - 1) (acc + n)

let () = Printf.printf "sum: %d\n%!" (sum 100 0)

(* TEST
 set OCAMLLIB = "${ocamlsrcdir}/stdlib";
 readonly_files = "link_guard_main.c link_guard_front.c link_guard_caller.c \
   link_guard_library.c link_guard_unit.ml";
 guard = "sh ${test_source_directory}/link_guard.sh";
 two_runtimes = "${test_source_directory}/link_guard.two_runtimes.reference";
 cc_link = "${mkexe} -I${runtime}";
 mixed = "link_guard_front.c camlcode.${objext} other.${libext} \
   link_guard_caller.c own.${libext} ${nativecc_libs} -o mixed.exe";
 linux;
 no-tsan;
 split [
 | axis = "fp";
 | axis = "sc";
 ]
 codegen_variant = "+${axis} -asan";
 variant_available;
 codegen_variant = "-${axis} -asan";
 variant_available;
 compiler_directory_suffix = ".${axis}";
 setup-ocamlopt.byte-build-env;
 script = "${guard} runtime ${stdlib} other.${libext}";
 script;
 script = "${guard} shared-runtime ${stdlib} other.so";
 script;
 flags = "-output-complete-obj -runtime-variant _pic";
 all_modules = "link_guard_unit.ml";
 program = "library.${objext}";
 ocamlopt.byte;
 all_modules = "link_guard_two_runtimes.ml";
 script = "${mkdll} -Wl,-Bsymbolic library.${objext} ${nativecc_libs} \
   -o library.so";
 script;
 codegen_variant = "+${axis} -asan";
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
 script = "${cc_link} -Wl,--no-as-needed link_guard_main.c \
   camlcode.${objext} ./own.so ./other.so ${nativecc_libs} -o own-first.exe";
 script;
 program = "./own-first.exe";
 run;
 check-program-output;
 script = "${cc_link} link_guard_library.c camlcode.${objext} own.${libext} \
   ${nativecc_libs} -o with-library.exe";
 script;
 program = "./with-library.exe";
 arguments = "./library.so";
 reference = "${test_source_directory}/link_guard.library.reference";
 run;
 check-program-output;
 arguments = "";
 script = "${cc_link} link_guard_main.c camlcode.${objext} ./other.so \
   ./own.so ${nativecc_libs} -o other-first.exe";
 script;
 script = "${guard} refuse-start ./other-first.exe";
 output = "start.output";
 script;
 reference = "${test_source_directory}/link_guard.start.reference";
 check-program-output;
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
   when the linker discards the sections that nothing refers to.

   With shared libraries nothing fails at link time, since each may define
   what the other defines. The program linked with the shared runtime of
   its variant alone runs, and so does the one linked with both when that
   runtime comes first: the program starts in it, and the other, which the
   link is told to keep, is not used. When the other comes first, the
   program starts in a runtime that it was not linked for: that runtime
   compares the name of its guard with the one in the startup object of
   the program, and stops.

   A runtime of another variant in the process is not an error by itself.
   One program, linked with the runtime of its variant, first loads a
   shared library that holds a unit compiled for the other variant, with
   the runtime of that variant (-output-complete-obj) and bound to its own
   symbols (-Bsymbolic), and starts it: the code of the library and then
   that of the program run, each in its own runtime.

   The variants have no AddressSanitizer: a C link that this test writes
   would need the sanitizer's own flags and runtime, which is not what it
   is about. *)

let rec sum n acc = if n = 0 then acc else sum (n - 1) (acc + n)

let () = Printf.printf "sum: %d\n%!" (sum 100 0)

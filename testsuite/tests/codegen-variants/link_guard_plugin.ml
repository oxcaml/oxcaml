(* TEST
 set OCAMLLIB = "${ocamlsrcdir}/stdlib";
 guard = "sh ${test_source_directory}/link_guard.sh";
 undefined = "${test_source_directory}/link_guard.undefined.reference";
 unit = "link_guard_unit";
 raw = "${ocamlrun} ${ocamlopt_byte} -shared";
 readonly_files = "${unit}.ml link_guard_printf_unit.ml link_guard_stub.c";
 shared-libraries;
 native-dynlink;
 split [
 | own = "-fp -asan"; other = "+fp -asan"; compiler_directory_suffix = ".fp";
 | own = "+poll -asan"; other = "-poll -asan";
   compiler_directory_suffix = ".poll";
 ]
 codegen_variant = "${other}";
 variant_available;
 codegen_variant = "${own}";
 variant_available;
 setup-ocamlopt.byte-build-env;
 flags = "-shared";
 all_modules = "${unit}.ml";
 program = "same.cmxs";
 ocamlopt.byte;
 script = "${raw} ${unit}.${objext} -o raw_same.cmxs";
 script;
 codegen_variant = "${other}";
 program = "other.cmxs";
 ocamlopt.byte;
 script = "cp ${unit}.${objext} other-unit.${objext}";
 script;
 all_modules = "link_guard_printf_unit.ml";
 program = "other_printf.cmxs";
 ocamlopt.byte;
 codegen_variant = "${own}";
 flags = "";
 module = "${unit}.ml";
 ocamlopt.byte;
 script = "cp other-unit.${objext} ${unit}.${objext}";
 script;
 module = "";
 all_modules = "${unit}.cmx";
 flags = "-shared";
 program = "mixed.cmxs";
 ocamlopt.byte;
 flags = "";
 program = "mixed.exe";
 compiler_output = "compiler-output.raw";
 ocamlopt_byte_exit_status = "2";
 ocamlopt.byte;
 script = "${guard} refusal other-unit.${objext} compiler-output.raw";
 output = "refusal.output";
 script;
 reference = "${undefined}";
 check-program-output;
 ocamlopt_byte_exit_status = "0";
 flags = "-I +dynlink";
 libraries = "dynlink";
 all_modules = "link_guard_plugin.ml";
 program = "${test_build_directory}/host.exe";
 ocamlopt.byte;
 arguments = "same.cmxs raw_same.cmxs other.cmxs other_printf.cmxs";
 output = "host.output";
 run;
 reference = "${test_source_directory}/link_guard_plugin.reference";
 check-program-output;
 script = "${guard} exports other.cmxs";
 output = "exports.output";
 script;
 reference = "${test_source_directory}/link_guard_plugin.exports.reference";
 check-program-output;
 script = "${guard} poll-exports host.exe";
 output = "poll-exports.output";
 script;
 reference =
   "${test_source_directory}/link_guard_plugin.poll-exports.reference";
 check-program-output;
 reference = "${undefined}";
 {
   script = "${guard} refuse other-unit.${objext} ${program} \
     other.cmxs mixed.cmxs";
   output = "refusal.output";
   script;
   check-program-output;
 }{
   arch_amd64;
   linux;
   codegen_variant = "${other}";
   flags = "-shared -internal-assembler";
   libraries = "";
   all_modules = "${unit}.ml";
   program = "other_internal.cmxs";
   ocamlopt.byte;
   program = "${test_build_directory}/host.exe";
   arguments = "other_internal.cmxs";
   output = "internal-host.output";
   run;
   reference =
     "${test_source_directory}/link_guard_plugin.internal-host.reference";
   check-program-output;
   reference = "${undefined}";
   script = "${guard} refuse other-unit.${objext} \
     ${test_build_directory}/host.exe other_internal.cmxs mixed.cmxs";
   output = "internal-refusal.output";
   script;
   check-program-output;
   script = "${guard} exports other_internal.cmxs";
   output = "internal-exports.output";
   script;
   reference =
     "${test_source_directory}/link_guard_plugin.internal-exports.reference";
   check-program-output;
 }{
   split [
   | no-frame_pointers; codegen_variant = "+fp -asan";
   | no-stack-checks; codegen_variant = "+sc -asan";
   ]
   variant_available;
   flags = "-a";
   libraries = "";
   all_modules = "${unit}.ml";
   program = "raw.cmxa";
   ocamlopt.byte;
   program = "${test_build_directory}/host.exe";
   output = "raw-refusal.output";
   script = "${raw} ${unit}.${objext} -o raw_other.cmxs";
   script;
   script = "${guard} refuse ${unit}.${objext} ${program} raw_other.cmxs";
   script;
   check-program-output;
   output = "raw-host.output";
   script = "${raw} raw.cmxa -o raw_empty.cmxs";
   script;
   script = "${ocamlrun} ${ocamlopt_byte} -c link_guard_stub.c";
   script;
   script = "${raw} link_guard_stub.${objext} -o raw_c.cmxs";
   script;
   arguments = "raw_empty.cmxs raw_c.cmxs";
   run;
   reference = "${test_source_directory}/link_guard_plugin.raw.reference";
   check-program-output;
 }
*)

(* The link-time guard of the codegen variant and plugins.

   The object files of a plugin refer to the guard of the frame-pointer,
   stack-check and AddressSanitizer settings that they were compiled for,
   and to that of their poll-insertion setting,
   like all generated code, and the startup code of the plugin defines the
   guards of the settings that the plugin was linked for, for the plugin
   only. So a plugin whose units agree with it can be opened by any
   program, and Dynlink, which has to open a plugin before it can read what
   it was compiled for, compares that with the program and explains a
   refusal: the plugin "other" below, compiled for another variant than
   the program.

   What Dynlink cannot see is an object file that does not match the unit
   information next to it. Here the object file of a unit compiled for the
   variant of the program is replaced by the one compiled for the other
   variant. The plugin "mixed", linked around it, cannot be opened: nothing
   defines the guard of that object file, neither the plugin, whose startup
   code defines the guards of its own settings, nor the program. The program
   linked from the same files does not link, for the same reason.

   The plugin "other_printf" is "other" with a use of the standard library.
   It can be opened as well, for Dynlink to refuse it in the same way: the
   standard libraries of two variants define the same symbols.

   A refused plugin stays in the program's address space. It must not
   export its guard, which would define it for the plugins opened later:
   "mixed" is opened after "other" and is still refused. Where the compiler
   can write object files itself instead of calling the assembler
   (-internal-assembler: x86-64 Linux), the same holds of "other_internal",
   which is "other" with its object files written that way: it is first
   opened alone, so that the refusal of "mixed" after it is not its own.

   The program does not export the guard of its poll-insertion setting
   either: an object file in a plugin, or in another image of the process,
   must not find it there.

   A plugin made from an object file alone has no unit information for
   Dynlink to compare with the program. Such a plugin does not define the
   guard of the runtime: the object file in it needs the one of the
   program. "raw_same" is loaded (and not run, for want of that
   information). "raw_other" is not opened: it is compiled and linked for a
   variant with frame pointers, or with stack checks, where the program
   has none, so that their runtimes differ. Plugins linked for that variant
   without an object file of generated code are opened: "raw_empty", made
   from an archive of which the link takes no unit, as build systems make
   for a library without modules, and "raw_c", made from a C object file.
   Such a plugin still defines the guard of its poll-insertion setting,
   which no program exports: one that differs from the program by poll
   insertion alone is opened (not tried here).

   All of this is done for two pairs of variants without AddressSanitizer:
   instrumented code needs the AddressSanitizer runtime, so that a plugin
   with it cannot be opened by a program without it, whatever else they
   agree on. Those of the first pair differ by frame pointers. Those of the
   second differ by poll insertion, and the program is the one with polls:
   the object file that takes the place of another is one without. (Each
   variant of a pair is the one that ocamltest selects for its own
   requirements, so the two can differ by another axis as well.) *)

let load plugin =
  match Dynlink.loadfile plugin with
  | () -> Printf.printf "%s: loaded\n%!" plugin
  | exception Dynlink.Error (Inconsistent_codegen_variant _) ->
    Printf.printf "%s: refused by Dynlink, as compiled for another variant\n%!"
      plugin
  | exception Dynlink.Error error ->
    Printf.printf "%s: %s\n%!" plugin (Dynlink.error_message error);
    exit 2

let () =
  for i = 1 to Array.length Sys.argv - 1 do
    load Sys.argv.(i)
  done

(* TEST
 readonly_files = "commandline_variant_unit.ml sc_unit.ml";
 codegen_variant = "+sc";
 variant_available;
 setup-ocamlopt.byte-build-env;
 script = "${ocamlrun} ${ocamlopt_byte} -c -o by_script.cmx sc_unit.ml";
 script;
 program = "${ocamlrun}";
 arguments = "${ocamlopt_byte} -c -o by_run.cmx sc_unit.ml";
 run;
 arguments = "";
 commandline = "-c -pp '${cc} -E -P -x c ${cflags} -I${runtime}' commandline_variant_unit.ml";
 ocamlopt.byte;
 commandline = "";
 modules = "sc_unit.ml";
 program = "by_ocamlmklib";
 ocamlmklib;
 program = "${test_build_directory}/commands_variant.exe";
 binary_modules = "by_script by_run commandline_variant_unit";
 libraries = "by_ocamlmklib";
 flags = "-noautolink";
 ocamlopt.byte;
 check-ocamlopt.byte-output;
 run;
*)

(* The commands that a test writes itself start the native compiler for the
   variant of the block, without selecting a variant or naming a library
   tree: a script, a program that the run action starts, a compiler that
   is given its whole command line, and ocamlmklib.  Each compiles a unit
   here.  The link that follows is the assertion: it is for the variant of
   the block and would refuse a unit compiled for another one.

   The command line is also read as a script is: cflags ends with the C
   flags of the variant.  Its unit goes through the C preprocessor with
   them, and records whether it saw the macro of the variant's axis.
   (ocamlmklib records a library of C stubs in the archive even when it is
   given no C object, hence -noautolink.) *)

let () =
  assert (By_script.f () = 42);
  assert (By_run.f () = 42);
  assert (Sc_unit.f () = 42);
  assert Commandline_variant_unit.stack_checks_in_c

(* TEST
(* This tests the consistency checks left pending by -persistent-deps.

   Y (an interface only) depends on Z, and X depends on Y. X is compiled
   with -persistent-deps, finding y.cmi through a manifest: x.cmi then
   records Y with its CRC and location, but not Y's imports, whose
   consistency is left to be checked by the linker, which loads y.cmi from
   the recorded location under -use-persistent-deps.

   M uses X and a version of Z, from libz or libz_alt. Compiled without
   -persistent-deps, it leaves nothing to be checked by its users: it has to
   load y.cmi itself.
*)

subdirectories = "libx liby libz libz_alt manifests";
set MANIFEST_FILES_ROOT = ".";
setup-ocamlc.byte-build-env;

flags = "-I libz -nocwd";
module = "libz/z.ml";
ocamlc.byte;

flags = "-I libz_alt -nocwd";
module = "libz_alt/z.ml";
ocamlc.byte;

flags = "-I libz -I liby -nocwd";
module = "liby/y.mli";
ocamlc.byte;

{
  (* Without the flag, x.cmi imports Z through Y, so M cannot use another
     version of Z. *)
  flags = "-I-manifest manifests/liby.txt -I libx -nocwd";
  module = "libx/x.ml";
  ocamlc.byte;
  program = "-null-crc libx/x.cmi";
  ocamlobjinfo;
  reference =
    "${test_source_directory}/pending_objinfo_without_flag.reference";
  check-program-output;
  flags = "-I libx -I libz_alt -nocwd";
  module = "libx/m.ml";
  setup-ocamlc.byte-build-env;
  ocamlc_byte_exit_status = "2";
  ocamlc.byte;
  compiler_reference =
    "${test_source_directory}/pending_inconsistent_compile.ocamlc.reference";
  check-ocamlc.byte-output;
}
{
  flags = "-persistent-deps -I-manifest manifests/liby.txt -I libx -nocwd";
  module = "libx/x.ml";
  ocamlc.byte;
  {
    (* With the flag, x.cmi imports Y with its location, and not Z. *)
    program = "-null-crc libx/x.cmi";
    output = "x.objinfo.output";
    ocamlobjinfo;
    reference = "${test_source_directory}/pending_objinfo.reference";
    check-program-output;
  }
  {
    (* M is compiled with the flag too, so that it passes the import of Y on
       as it is: Y's imports are checked at link time, from the recorded
       location under -use-persistent-deps. *)
    flags = "-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    module = "";
    flags = "-use-persistent-deps";
    program = "./m.byte";
    all_modules = "libz/z.cmo libx/x.cmo libx/m.cmo";
    ocamlc.byte;
    output = "m.output";
    run;
    reference = "${test_source_directory}/pending_run.reference";
    check-program-output;
  }
  {
    (* Without -use-persistent-deps, y.cmi is looked up in the load path... *)
    flags = "-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    module = "";
    flags = "-I liby";
    program = "./m.byte";
    all_modules = "libz/z.cmo libx/x.cmo libx/m.cmo";
    ocamlc.byte;
    output = "m.load_path.output";
    run;
    reference = "${test_source_directory}/pending_run.reference";
    check-program-output;
  }
  {
    (* ... and it is an error if it is not there. *)
    flags = "-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    module = "";
    flags = "";
    program = "./m.byte";
    all_modules = "libz/z.cmo libx/x.cmo libx/m.cmo";
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_without_flag.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* An executable has no place to record where its dependencies are. *)
    flags = "-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    module = "";
    flags = "-persistent-deps -use-persistent-deps";
    program = "./m.byte";
    all_modules = "libz/z.cmo libx/x.cmo libx/m.cmo";
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_executable.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* M compiles against another version of Z, since X does not import Z;
       the linker then finds that y.cmi disagrees with M over Z. *)
    flags = "-persistent-deps -I libx -I libz_alt -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    module = "";
    flags = "-use-persistent-deps";
    program = "./m.byte";
    all_modules = "libz_alt/z.cmo libx/x.cmo libx/m.cmo";
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_inconsistent_link.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* A recorded location that cannot be loaded is an error. *)
    flags = "-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    MANIFEST_FILES_ROOT = "nowhere";
    module = "";
    flags = "-use-persistent-deps";
    program = "./m.byte";
    all_modules = "libz/z.cmo libx/x.cmo libx/m.cmo";
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_location_missing.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* Without -persistent-deps, M leaves nothing to be checked by its users:
       it loads y.cmi, from the recorded location here, and imports Y without
       the location, and Z. *)
    flags = "-use-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    program = "-null-crc libx/m.cmi";
    output = "m.objinfo.output";
    ocamlobjinfo;
    reference = "${test_source_directory}/pending_objinfo_resolved.reference";
    check-program-output;
  }
  {
    (* It then finds the inconsistency itself. *)
    flags = "-use-persistent-deps -I libx -I libz_alt -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_resolved_inconsistent.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* Without -use-persistent-deps, y.cmi is looked up in the load path... *)
    flags = "-I libx -I libz -H liby -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    program = "-null-crc libx/m.cmi";
    output = "m.objinfo.load_path.output";
    ocamlobjinfo;
    reference = "${test_source_directory}/pending_objinfo_resolved.reference";
    check-program-output;
  }
  {
    (* ... and it is an error if it is not there. *)
    flags = "-I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_unresolved.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* An archive made with -persistent-deps passes the import of Y on as it
       is, without loading y.cmi. *)
    module = "";
    flags = "-a -persistent-deps";
    program = "libx/x.cma";
    all_modules = "libx/x.cmo";
    ocamlc.byte;
    program = "-null-crc libx/x.cma";
    output = "x.cma.objinfo.output";
    ocamlobjinfo;
    reference = "${test_source_directory}/pending_objinfo_cma.reference";
    check-program-output;
  }
  {
    (* Without it, the archive leaves nothing to be checked by its users. *)
    module = "";
    flags = "-a -use-persistent-deps";
    program = "libx/x.cma";
    all_modules = "libx/x.cmo";
    ocamlc.byte;
    program = "-null-crc libx/x.cma";
    output = "x.cma.objinfo.resolved.output";
    ocamlobjinfo;
    reference =
      "${test_source_directory}/pending_objinfo_cma_resolved.reference";
    check-program-output;
  }
  {
    module = "";
    flags = "-a";
    program = "libx/x.cma";
    all_modules = "libx/x.cmo";
    compiler_output = "archive.output";
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_archive_unresolved.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* S mentions Y in its interface, with its location. N, whose interface
       mentions Y through S, keeps the location under -persistent-deps, so
       that P finds y.cmi there. *)
    flags = "-persistent-deps -I-manifest manifests/liby.txt -I libx -nocwd";
    module = "libx/s.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    flags = "-persistent-deps -use-persistent-deps -I libx -nocwd";
    module = "libx/n.ml";
    ocamlc.byte;
    flags = "-use-persistent-deps -I libx -nocwd";
    module = "libx/p.ml";
    ocamlc.byte;
  }
  {
    (* Without -persistent-deps, N drops the location: P needs Y on its load
       path. *)
    flags = "-persistent-deps -I-manifest manifests/liby.txt -I libx -nocwd";
    module = "libx/s.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    flags = "-use-persistent-deps -I libx -nocwd";
    module = "libx/n.ml";
    ocamlc.byte;
    {
      flags = "-use-persistent-deps -I libx -nocwd";
      module = "libx/p.ml";
      ocamlc_byte_exit_status = "2";
      ocamlc.byte;
      compiler_reference =
        "${test_source_directory}/pending_stripped.ocamlc.reference";
      check-ocamlc.byte-output;
    }
    {
      flags = "-use-persistent-deps -I libx -H liby -nocwd";
      module = "libx/p.ml";
      ocamlc.byte;
    }
  }
  {
    (* The same, linking natively. *)
    native-compiler;
    setup-ocamlopt.byte-build-env;
    flags = "-I libz -nocwd";
    module = "libz/z.ml";
    ocamlopt.byte;
    flags = "-I libz_alt -nocwd";
    module = "libz_alt/z.ml";
    ocamlopt.byte;
    flags = "-I libz -I liby -nocwd";
    module = "liby/y.mli";
    ocamlopt.byte;
    flags = "-persistent-deps -I-manifest manifests/liby.txt -I libx -nocwd";
    module = "libx/x.ml";
    ocamlopt.byte;
    flags = "-persistent-deps -I libx -I libz_alt -nocwd";
    module = "libx/m.ml";
    ocamlopt.byte;
    module = "";
    flags = "-use-persistent-deps";
    program = "./m.exe";
    all_modules = "libz_alt/z.cmx libx/x.cmx libx/m.cmx";
    compiler_output = "native_link.output";
    ocamlopt_byte_exit_status = "2";
    ocamlopt.byte;
    compiler_reference =
      "${test_source_directory}/pending_inconsistent_link.ocamlopt.reference";
    check-ocamlopt.byte-output;
  }
  {
    (* A native archive made with -persistent-deps passes the import of Y on
       with its location, and one made without it leaves nothing pending. *)
    native-compiler;
    setup-ocamlopt.byte-build-env;
    flags = "-I libz -nocwd";
    module = "libz/z.ml";
    ocamlopt.byte;
    flags = "-I libz -I liby -nocwd";
    module = "liby/y.mli";
    ocamlopt.byte;
    flags = "-persistent-deps -I-manifest manifests/liby.txt -I libx -nocwd";
    module = "libx/x.ml";
    ocamlopt.byte;
    {
      module = "";
      flags = "-a -persistent-deps";
      program = "libx/x.cmxa";
      all_modules = "libx/x.cmx";
      ocamlopt.byte;
      program = "-null-crc -no-approx -no-code libx/x.cmxa";
      output = "x.cmxa.objinfo.output";
      ocamlobjinfo;
      reference = "${test_source_directory}/pending_objinfo_cmxa.reference";
      check-program-output;
    }
    {
      module = "";
      flags = "-a -use-persistent-deps";
      program = "libx/x.cmxa";
      all_modules = "libx/x.cmx";
      ocamlopt.byte;
      program = "-null-crc -no-approx -no-code libx/x.cmxa";
      output = "x.cmxa.objinfo.resolved.output";
      ocamlobjinfo;
      reference =
        "${test_source_directory}/pending_objinfo_cmxa_resolved.reference";
      check-program-output;
    }
  }
}
*)

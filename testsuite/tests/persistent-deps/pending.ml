(* TEST
(* This tests the consistency checks left pending by -persistent-deps.

   Y (an interface only) depends on Z, and X depends on Y. X is compiled
   with -persistent-deps, finding y.cmi through a manifest: x.cmi then
   records Y with its CRC and location, but not Y's imports, whose
   consistency is left to be checked by the users of X. They load y.cmi from
   the recorded location, or look it up in the load path under
   -ignore-persistent-deps.

   M uses X and a version of Z, from libz or libz_alt. Compiled without
   -persistent-deps, it leaves nothing to be checked by its users: it has to
   load y.cmi itself.
*)

subdirectories = "libx liby liby_alt libz libz_alt manifests";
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

(* Another interface for Y, which no manifest points to. *)
flags = "-I libz -I liby_alt -nocwd";
module = "liby_alt/y.mli";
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
       as it is: Y's imports are checked at link time, loading y.cmi from the
       recorded location. *)
    flags = "-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    module = "";
    flags = "";
    program = "./m.byte";
    all_modules = "libz/z.cmo libx/x.cmo libx/m.cmo";
    ocamlc.byte;
    output = "m.output";
    run;
    reference = "${test_source_directory}/pending_run.reference";
    check-program-output;
  }
  {
    (* Under -ignore-persistent-deps, the linker looks y.cmi up in the load
       path instead. *)
    flags = "-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    module = "";
    program = "./m.byte";
    all_modules = "libz/z.cmo libx/x.cmo libx/m.cmo";
    {
      (* The one it finds there is checked as the recorded one would be. *)
      flags = "-ignore-persistent-deps -I liby";
      ocamlc.byte;
      output = "m.ignore.output";
      run;
      reference = "${test_source_directory}/pending_run.reference";
      check-program-output;
    }
    {
      (* One that is not the interface X was compiled against is rejected. *)
      flags = "-ignore-persistent-deps -I liby_alt";
      compiler_output = "ignore_wrong_link.output";
      ocamlc_byte_exit_status = "2";
      ocamlc.byte;
      compiler_reference =
        "${test_source_directory}/pending_ignore_wrong_link.ocamlc.reference";
      check-ocamlc.byte-output;
    }
    {
      (* Not finding it is an error. *)
      flags = "-ignore-persistent-deps";
      compiler_output = "ignore_absent_link.output";
      ocamlc_byte_exit_status = "2";
      ocamlc.byte;
      compiler_reference =
        "${test_source_directory}/pending_ignore_absent_link.ocamlc.reference";
      check-ocamlc.byte-output;
    }
  }
  {
    (* An executable has no place to record where its dependencies are. *)
    flags = "-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    module = "";
    flags = "-persistent-deps";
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
    program = "./m.byte";
    all_modules = "libz_alt/z.cmo libx/x.cmo libx/m.cmo";
    ocamlc_byte_exit_status = "2";
    {
      flags = "";
      ocamlc.byte;
      compiler_reference =
        "${test_source_directory}/pending_inconsistent_link.ocamlc.reference";
      check-ocamlc.byte-output;
    }
    {
      (* So does it with the y.cmi of the load path. *)
      flags = "-ignore-persistent-deps -I liby";
      compiler_output = "ignore_inconsistent_link.output";
      ocamlc.byte;
      compiler_reference =
        "${test_source_directory}/pending_ignore_inconsistent_link.ocamlc.reference";
      check-ocamlc.byte-output;
    }
  }
  {
    (* A recorded location that cannot be loaded is an error, even with
       y.cmi on the load path. *)
    flags = "-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    MANIFEST_FILES_ROOT = "nowhere";
    module = "";
    flags = "-I liby";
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
       it loads y.cmi from the recorded location, and imports Y without the
       location, and Z. *)
    flags = "-I libx -I libz -nocwd";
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
    flags = "-I libx -I libz_alt -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_resolved_inconsistent.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* It does not fall back on the load path when y.cmi is not at the
       recorded location. *)
    MANIFEST_FILES_ROOT = "nowhere";
    flags = "-I libx -I libz -H liby -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_location_missing_compile.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* Under -ignore-persistent-deps, M looks y.cmi up in the load path
       instead, and checks the one it finds there in the same way. *)
    flags = "-ignore-persistent-deps -I libx -I libz -H liby -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc.byte;
    program = "-null-crc libx/m.cmi";
    output = "m.objinfo.ignore.output";
    ocamlobjinfo;
    reference = "${test_source_directory}/pending_objinfo_resolved.reference";
    check-program-output;
  }
  {
    (* One that is not the interface X was compiled against is rejected. *)
    flags = "-ignore-persistent-deps -I libx -I libz -H liby_alt -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_ignore_wrong_compile.ocamlc.reference";
    check-ocamlc.byte-output;
  }
  {
    (* Not finding it is an error. *)
    flags = "-ignore-persistent-deps -I libx -I libz -nocwd";
    module = "libx/m.ml";
    setup-ocamlc.byte-build-env;
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_ignore_absent_compile.ocamlc.reference";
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
    flags = "-a";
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
    (* The same, with the y.cmi of the load path. *)
    module = "";
    flags = "-a -ignore-persistent-deps -I liby";
    program = "libx/x.cma";
    all_modules = "libx/x.cmo";
    ocamlc.byte;
    program = "-null-crc libx/x.cma";
    output = "x.cma.objinfo.ignore.output";
    ocamlobjinfo;
    reference =
      "${test_source_directory}/pending_objinfo_cma_resolved.reference";
    check-program-output;
  }
  {
    (* Not finding it is an error. *)
    module = "";
    flags = "-a -ignore-persistent-deps";
    program = "libx/x.cma";
    all_modules = "libx/x.cmo";
    compiler_output = "archive.output";
    ocamlc_byte_exit_status = "2";
    ocamlc.byte;
    compiler_reference =
      "${test_source_directory}/pending_ignore_absent_archive.ocamlc.reference";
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
    flags = "-persistent-deps -I libx -nocwd";
    module = "libx/n.ml";
    ocamlc.byte;
    flags = "-I libx -nocwd";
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
    flags = "-I libx -nocwd";
    module = "libx/n.ml";
    ocamlc.byte;
    {
      flags = "-I libx -nocwd";
      module = "libx/p.ml";
      ocamlc_byte_exit_status = "2";
      ocamlc.byte;
      compiler_reference =
        "${test_source_directory}/pending_stripped.ocamlc.reference";
      check-ocamlc.byte-output;
    }
    {
      flags = "-I libx -H liby -nocwd";
      module = "libx/p.ml";
      ocamlc.byte;
    }
    {
      (* Type-checking Q looks Y up in the load path for N, in vain, which
         does not prevent y.cmi from being loaded from the location recorded
         in x.cmi then. *)
      flags = "-I libx -nocwd";
      module = "libx/q.ml";
      ocamlc.byte;
      program = "-null-crc libx/q.cmi";
      output = "q.objinfo.output";
      ocamlobjinfo;
      reference =
        "${test_source_directory}/pending_objinfo_resolved_after_lookup.reference";
      check-program-output;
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
    flags = "-I libz -I liby_alt -nocwd";
    module = "liby_alt/y.mli";
    ocamlopt.byte;
    flags = "-persistent-deps -I-manifest manifests/liby.txt -I libx -nocwd";
    module = "libx/x.ml";
    ocamlopt.byte;
    {
      flags = "-persistent-deps -I libx -I libz_alt -nocwd";
      module = "libx/m.ml";
      ocamlopt.byte;
      module = "";
      flags = "";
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
      flags = "-persistent-deps -I libx -I libz -nocwd";
      module = "libx/m.ml";
      ocamlopt.byte;
      module = "";
      program = "./m.exe";
      all_modules = "libz/z.cmx libx/x.cmx libx/m.cmx";
      {
        flags = "";
        ocamlopt.byte;
        output = "m.native.output";
        run;
        reference = "${test_source_directory}/pending_run.reference";
        check-program-output;
      }
      {
        flags = "-ignore-persistent-deps -I liby";
        ocamlopt.byte;
        output = "m.native.ignore.output";
        run;
        reference = "${test_source_directory}/pending_run.reference";
        check-program-output;
      }
      {
        flags = "-ignore-persistent-deps -I liby_alt";
        compiler_output = "native_ignore_wrong_link.output";
        ocamlopt_byte_exit_status = "2";
        ocamlopt.byte;
        compiler_reference =
          "${test_source_directory}/pending_ignore_wrong_link.ocamlopt.reference";
        check-ocamlopt.byte-output;
      }
      {
        flags = "-ignore-persistent-deps";
        compiler_output = "native_ignore_absent_link.output";
        ocamlopt_byte_exit_status = "2";
        ocamlopt.byte;
        compiler_reference =
          "${test_source_directory}/pending_ignore_absent_link.ocamlopt.reference";
        check-ocamlopt.byte-output;
      }
    }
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
      flags = "-a";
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

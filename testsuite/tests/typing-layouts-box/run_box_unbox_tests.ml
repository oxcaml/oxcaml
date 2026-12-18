(* TEST
 readonly_files = "generate_box_unbox_tests.ml";
 (* Generate [generated_box_unbox_test.ml] with [generate_box_unbox_tests.ml].
    This doesn't actually run the test; it just checks that the generated test
    program (which is separately run by the test harness) is up to date.
    Promoting this test regenerates it. *)
 setup-ocamlopt.opt-build-env;
 program = "${test_build_directory}/generate.out";
 all_modules = "generate_box_unbox_tests.ml";
 ocamlopt.opt;
 output = "${test_build_directory}/generated_box_unbox_test.ml.corrected";
 run;
 output = "${test_build_directory}/generated_box_unbox_test.ml.corrected";
 reference = "${test_source_directory}/generated_box_unbox_test.ml";
 check-program-output;
*)

(* TEST
 script = "sh ${test_source_directory}/nested-ocamltest.sh ${ocamlsrcdir}/ocamltest/ocamltest ${settings}";
 stdout = "nested-ocamltest.output";
 stderr = "nested-ocamltest.output";
 split [
 | set settings = ":verbose=0:_:g=1";
 | set settings = "verbose=0,_,g=1,can-discard=\$x";
   codegen_variant = "+poll";
   variant_available;
 ]
 set OCAMLPARAM = "${settings}";
 script;
*)

(* An ocamltest that a test starts runs its own tests for their own
   variants, whatever the variant of the test that started it: what that
   variant put in OCAMLPARAM is not for its tests, and the rest of the
   value is.  ocamltest does not start with any other setting of an axis
   in OCAMLPARAM.  The second alternative runs where the compiler under
   test has a variant with poll insertion; its value has a dollar sign,
   which is a character like another there. *)

(* TEST
 {
   script = "sh ${test_source_directory}/codegen-variant-selection.sh ${ocamlsrcdir}/ocamltest/ocamltest";
   stdout = "codegen-variant-selection.output";
   stderr = "codegen-variant-selection.output";
   script;
 }{
   codegen_variant = "+fp -sc";
   variant_available;
   frame_pointers;
   no-stack-checks;
   script = "true";
   script;
 }
*)

(* A value of codegen_variant that is neither the name of a variant nor
   requirements is an error of the test, wherever the selection is read:
   variant_available fails on it, where it skips for a variant that the
   compiler under test does not have, and so does a block that has only a
   script, or predicates that the misspelled value would otherwise
   satisfy.

   A block that selects a variant that the compiler under test does not
   have, and that variant_available does not guard, fails as well: its
   script would run for another variant.

   Requirements are signed axes, with blanks between them.  The script
   checks how they are read in any order, that a value without a leading
   sign is a name whatever hyphens it has, and what the error says for the
   values that are neither requirements nor a name.  The last block
   runs where the compiler under test has a variant with frame pointers
   and without stack checks. *)

(* TEST
 codegen_variant = "+sc";
 variant_available;
 script = "sh ${test_source_directory}/inherited-ocamlparam.sh ${ocamlsrcdir}/ocamltest/ocamltest";
 script;
*)

(* The commands of a block that runs for a codegen variant get the keys of
   the variant in front of the OCAMLPARAM that they would otherwise see,
   and the rest of that value as it is: the one that ocamltest inherited,
   in which a '$' or a backslash is a character like another, or the one
   that the test set, expanded once.  The script runs ocamltest on two
   such tests and checks what their commands see.  It runs where the
   compiler under test has a variant with stack checks. *)

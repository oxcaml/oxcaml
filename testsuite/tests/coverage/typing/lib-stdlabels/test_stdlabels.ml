(* TEST
 flags = "-nolabels";
 oxpect;
*)

(* From testsuite/tests/lib-stdlabels/test_stdlabels.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, converted to
   oxpect. *)

module A : module type of Array = ArrayLabels

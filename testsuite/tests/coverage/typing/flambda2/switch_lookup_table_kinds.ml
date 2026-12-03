(* TEST
 flambda2;
 flags += " -flambda2-inline-small-function-size 0";
 flags += " -flambda2-inline-large-function-size 0";
 flags += " -O3";
 flags += " -cfg-prologue-shrink-wrap";
 flags += " -x86-peephole-optimize";
 flags += " -regalloc-param SPLIT_AROUND_LOOPS:on";
 flags += " -regalloc-param AFFINITY:on -regalloc irc";
 flags += " -cfg-merge-blocks";
 oxpect;
*)

(* From testsuite/tests/flambda2/switch_lookup_table_kinds.ml (expect test) as
   it was before Leo White (AI)'s tests: the items of it that reach code that
   no other test in stage 1 reaches, converted to oxpect. *)

external untag_int : int -> int# = "%untag_int"
[%%expect.type {|
external untag_int : int -> int# = "%untag_int"
|}]

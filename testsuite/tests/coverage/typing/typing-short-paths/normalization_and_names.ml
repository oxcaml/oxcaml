(* TEST
 flags = " -short-paths ";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-short-paths/normalization_and_names.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

type my_int32 = int32_u
[%%expect.type {|
type my_int32 = int32_u
|}]

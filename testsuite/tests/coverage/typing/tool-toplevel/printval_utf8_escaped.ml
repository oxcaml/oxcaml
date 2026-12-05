(* TEST
 set OCAMLTOP_UTF_8 = "false";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-toplevel/printval_utf8_escaped.ml, an expect test. *)

(* With [OCAMLTOP_UTF_8=false], the toplevel escapes every non-ASCII byte of
   a string, as OCaml's [%S] does. *)
let x = "caf\xc3\xa9\n"
[%%expect.type {|
val x : string
|}]


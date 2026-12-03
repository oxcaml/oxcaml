(* TEST
 set OCAMLTOP_UTF_8 = "maybe";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-toplevel/printval_utf8_invalid.ml, an expect test. *)

(* An [OCAMLTOP_UTF_8] that isn't a boolean is ignored: the toplevel prints
   the UTF-8 bytes of a string as they are, escaping only control
   characters. *)
let x = "caf\xc3\xa9\n"
[%%expect.type {|
val x : string
|}]


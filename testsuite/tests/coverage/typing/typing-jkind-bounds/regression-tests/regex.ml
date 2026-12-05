(* TEST
 flags = "-extension small_numbers -no-ikinds";
 oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/regression-tests/regex.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a ast : immutable_data with 'a =
  | Alt : 'a list -> 'a ast
[@@unsafe_allow_any_mode_crossing]
[%%expect.type {|
type 'a ast : immutable_data with 'a = Alt : 'a list -> 'a ast
[@@unsafe_allow_any_mode_crossing]
|}]



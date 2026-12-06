(* TEST
   flags = "-no-ikinds";
   oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/right_kinds.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Test that "with" syntax isn't allowed in locations that expect a right-kind *)

type ('a : immutable_data with int) t
[%%expect.error {|
File "_", line 1, characters 31-34:
Error: 'with' syntax is not allowed on a right kind.
|}]



(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modal-kinds/principal.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a pair = Pair of 'a * 'a
[%%expect.type {|
type 'a pair = Pair of 'a * 'a
|}]



let string_escape_l (y @ local) = let Pair (x, _) = Pair (y, "hello") in x
[%%expect.error {|
File "_", line 1, characters 73-74:
Error: This value is local
         because it is contained (via constructor Pair) in the value at file "<phrase_1>", line 1, characters 38-49
         which is local
         because it is allocated at file "<phrase_1>", line 1, characters 52-69 containing data
         which is local to the parent region
         because it contains (via constructor Pair) the expression at file "<phrase_1>", line 1, characters 58-59
         which is local to the parent region.
       However, the highlighted expression is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]




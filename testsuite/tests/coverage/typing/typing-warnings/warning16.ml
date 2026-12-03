(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-warnings/warning16.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)
class bar ?x = object end
[%%expect.warn {|
File "_", line 1, characters 11-12:
Warning 16 [unerasable-optional-argument]: this optional argument cannot be erased.
|}]
[%%expect.type {|
class bar : ?x:'a -> object  end
|}]



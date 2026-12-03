(* TEST
 oxpect;
*)

(* From testsuite/tests/messages/spellcheck.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* The goal of this test is exhaustively cover all spellcheck-style
   error messages in the compiler. *)

(* {1 toplevel/common.ml} *)

;;

(* {1 typing/env.ml} *)
let _ = Fun.pratect
[%%expect.error {|
File "_", line 1, characters 8-19:
Error: Unbound value Fun.pratect
Hint:   Did you mean Fun.protect?
|}]
;;

let x : int option = Same 42
[%%expect.error {|
File "_", line 1, characters 21-25:
Error: This variant expression is expected to have type int option
       There is no constructor Same within type option
Hint:             Did you mean Some?
|}]
;;

module type Foobar = sig end
[%%expect.type {|
module type Foobar = sig end
|}]
module Foo : Foobaz = struct end
[%%expect.error {|
File "_", line 1, characters 13-19:
Error: Unbound module type Foobaz
Hint:         Did you mean Foobar?
|}]
;;

class type foobar = object end
[%%expect.type {|
class type foobar = object  end
|}]
let _ : #foobaz = object end
[%%expect.error {|
File "_", line 1, characters 9-15:
Error: Unbound class type foobaz
Hint:        Did you mean foobar?
|}]
;;

let _ =
  let foobaz = 42 in
  object
    val mutable foobar = foobaz
    method update n = foobaz <- n
  end
[%%expect.error {|
File "_", line 4, characters 22-33:
Error:   The value foobaz is not an instance variable or mutable variable
Hint: Did you mean foobar?
|}]
;;

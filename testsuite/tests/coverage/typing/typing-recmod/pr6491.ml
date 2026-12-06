(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-recmod/pr6491.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module rec Foo : sig class type c = object method x : int end end = Foo
and Bar : sig class type c = object inherit Foo.c end end = Bar
and Baz : sig class type c = object inherit Bar.c end end = Baz
[%%expect.error {|
File "_", line 1, characters 44-47:
Error: This class type is recursive. This use of the class type Foo.c
       from the recursive module Foo within the definition of
       the class type c in the recursive module Bar
       makes the module type of Bar depend on the module type of Foo.
       Such recursive definitions of class types within recursive modules
       are not allowed.
|}]


module rec Foo : sig class type c = object inherit Foo.c end end = Foo
[%%expect.error {|
File "_", line 1, characters 51-54:
Error: This class type is recursive. This use of the class type Foo.c
       from the recursive module Foo within the definition of
       the class type c in the recursive module Foo
       makes the module type of Foo depend on itself.
       Such recursive definitions of class types within recursive modules
       are not allowed.
|}]



(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-private/invalid_private_row.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(** Error message for trying to make private a row type variable
    that only exists syntactically *)

type a = [`A | `C | `D]
[%%expect.type {|
type a = [ `A | `C | `D ]
|}]
type b = [`B | `D | `E]
[%%expect.type {|
type b = [ `B | `D | `E ]
|}]
type c = private [< a | b > `A `B `C `D `E]
[%%expect.error {|
File "_", line 1, characters 0-43:
Error: This private row type declaration is invalid.
       The type expression on the right-hand side reduces to
         [ `A | `B | `C | `D | `E ]
       which does not have a free row type variable.
Hint: If you intended to define a private type abbreviation, write explicitly
  private [ `A | `B | `C | `D | `E ]
|}]


type u = private < x:int; .. > as 'a constraint 'a = < x: int >
[%%expect.error {|
File "_", line 1, characters 0-63:
Error: This private row type declaration is invalid.
       The type expression on the right-hand side reduces to
         < x : int >
       which does not have a free row type variable.
Hint: If you intended to define a private type abbreviation, write explicitly
  private < x : int >
|}]



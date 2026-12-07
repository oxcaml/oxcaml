(* TEST
 oxpect;
*)

(* Shadowing an included item that a later item's type refers to is an error
   at the end of typing the whole file: nothing else is typed or run. *)

let x = 1

type t = A

let a = A

type t = B
[%%expect.error {|
Line 1, characters 0-10:
1 | type t = B
    ^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/1".
Line 1, characters 0-10:
1 | type t = A
    ^^^^^^^^^^
  Type "t/2" came from this include.
Line 1, characters 4-5:
1 | let a = A
        ^
  The value "a" has no valid type if "t/2" is shadowed.
|}]

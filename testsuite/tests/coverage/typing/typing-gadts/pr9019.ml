(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/pr9019.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* #9019 by Leo White *)
type _ a_or_b =
  A_or_B : [< `A of string | `B of int] a_or_b
[%%expect.type {|
type _ a_or_b = A_or_B : [< `A of string | `B of int ] a_or_b
|}]

type _ a =
  | A : [> `A of string] a
  | Not_A : _ a
[%%expect.type {|
type _ a = A : [> `A of string ] a | Not_A : 'a a
|}]

let f (type x) (a : x a) (a_or_b : x a_or_b) (x : x) =
  match a, a_or_b, x with
  | Not_A, A_or_B, `B i -> print_int i
  | _, A_or_B, `A s -> print_string s
[%%expect.warn {|
File "_", lines 1-3, characters 2-37:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: (A, A_or_B, `B _)
|}]
[%%expect.type {|
val f : 'x a -> 'x a_or_b -> 'x -> unit
|}]

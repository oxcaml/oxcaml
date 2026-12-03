(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/pr7712.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a or_error = string
[%%expect.type {|
type 'a or_error = string
|}]

type ('a, 'b) t_ =
  | Bar : ('a, 'a or_error) t_
[%%expect.type {|
type ('a, 'b) t_ = Bar : ('a, 'a or_error) t_
|}]

type 'a t = ('a, 'a) t_
[%%expect.type {|
type 'a t = ('a, 'a) t_
|}]

let f : type a. a t -> a t = function
  | Bar -> Bar
[%%expect.type {|
val f : 'a t -> 'a t
|}]
;;
;;

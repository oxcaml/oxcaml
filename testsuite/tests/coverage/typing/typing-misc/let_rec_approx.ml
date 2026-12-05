(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/let_rec_approx.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* A single [_] argument stands for all the parameters of a multi-parameter
   type, in return annotations as well as in binding annotations. *)
module N = struct type ('a, 'b) t = A of 'a | B of 'b end
[%%expect.type {|
module N : sig type ('a, 'b) t = A of 'a | B of 'b end
|}]

let rec f () : (_, _) N.t = match f () with A x -> N.A x | B x -> N.B x
[%%expect.type {|
val f : unit -> ('a, 'b) N.t
|}]

let rec f () : _ N.t = match f () with A x -> N.A x | B x -> N.B x
[%%expect.type {|
val f : unit -> ('a, 'b) N.t
|}]

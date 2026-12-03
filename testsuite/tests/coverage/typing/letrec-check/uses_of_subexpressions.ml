(* TEST
 flags = "-extension-universe alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/letrec-check/uses_of_subexpressions.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* An application inspects the arguments that are passed, and stores the
   arguments that follow an omitted one in a closure. *)
let f ~a:_ ~b:_ ~c:_ = ()
[%%expect.type {|
val f : a:'a -> b:'b -> c:'c -> unit
|}]

let rec x = [ f ~b:x ~c:x ]
[%%expect.type {|
val x : (a:'a -> unit) list
|}]

(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-misc/conditional_arguments.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

(* An argument whose type is inferred without using the expected type (here
   a conditional whose branches are both variables) gets its optional
   parameters applied to fit the expected type. *)
let apply (k : unit -> int) = k ()
[%%expect.type {|
val apply : (unit -> int) -> int
|}]
let f ?(x = 1) () = x
[%%expect.type {|
val f : ?x:int -> unit -> int
|}]
let a1 c = apply (if c then f else f)
[%%expect.type {|
val a1 : bool -> int
|}]

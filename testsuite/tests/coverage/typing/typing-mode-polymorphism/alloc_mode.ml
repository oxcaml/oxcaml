(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)

(* From testsuite/tests/typing-mode-polymorphism/alloc_mode.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* if explicitly annotated, the returned function is local [function[L]],
  the inner [x] is returned locally *)
let fst_local (x @ local) = exclave_ fun y -> x
[%%expect.type {|
val fst_local : 'a @ [< 'm > local] -> 'b @ 'n -> 'a @ [> 'm | local]
|}]
[%%expect.lambda {|
fst_local =
  (function {nlocal = 1} x[L]? : stack (function[L] {nlocal = 1} y[L]? x))
fst_local = (field_imm 0 include)
|}]

let foo () =
  exclave_ (fst_local 42)
[%%expect.type {|
val foo : unit @ 'm -> ('a @ 'n -> int @ [> local]) @ [> local dynamic]
|}]
[%%expect.lambda {|
foo =
  (function {nlocal = 1} param[L][value<int>] : stack
    (apply[L] fst_local 42))
|}]

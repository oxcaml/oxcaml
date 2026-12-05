(* TEST
    oxpect;
*)

(* From testsuite/tests/typing-modes/lazy.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* The thunk and the result are required to be global. This is only because we
don't support allocating lazy values on the stack. *)
let foo () =
    lazy (let x @ local = "hello" in x)
[%%expect.error {|
File "_", line 1, characters 37-38:
Error: This value is local
       but is expected to be global
         because it is a lazy expression and thus needs to be allocated on the heap.
|}]

(* For simplicity, we also require them to be [unyielding]. *)
let foo (x @ yielding) =
    lazy (let _ = x in ())
[%%expect.error {|
File "_", line 1, characters 18-19:
Error: The value x is yielding
       but is expected to be unyielding
         because it is used inside the lazy expression at file "<phrase_1>", line 1, characters 4-26
         which is expected to be unyielding
         because lazy expressions always need to be allocated on the heap.
|}]

(* TEST
 flags += "-strict-sequence";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-void/type_directed_disambiguation.ml
   (expect test), with -principal, as the expect tool also runs it: the items of
   it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

(* Principality *)
let g #() = #()
[%%expect.type {|
val g : unit# -> unit#
|}]
let f x = g x; x; 42
[%%expect.warn {|
File "_", line 1, characters 15-16:
Warning 18 [not-principal]: this type-based unit# disambiguation is not
  principal.
|}]
[%%expect.type {|
val f : unit# -> int
|}]

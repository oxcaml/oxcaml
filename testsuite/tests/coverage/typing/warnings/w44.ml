(* TEST
 flags = "-w +A";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/warnings/w44.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M = struct let f () = 1 end
[%%expect.type {|
module M : sig val f : unit -> int end
|}]

let g f = f (); M.(f ())
[%%expect.warn {|
File "_", line 1, characters 16-17:
Warning 44 [open-shadow-identifier]: this open statement shadows the
  value identifier f (which is later used)
|}]
[%%expect.type {|
val g : (unit -> 'a) -> int
|}]

(* regression test for #12494

   When checking 'let f ...' functions, the type-checker sometimes
   inserts a dummy 'unbound' variable 'f' in the environment to detect
   failed lookups on 'f' in the definition and hint at a missing 'rec'
   keyword. Ensure that those dummy bindings do not result in
   shadowing warnings.
*)
let f () = M.(f ())
[%%expect.type {|
val f : unit -> int
|}]

(* TEST
  flags+="-extension mode_alpha";
  flags += " -principal";
  oxpect;
*)

(* From testsuite/tests/typing-modes/functor.ml (expect test), with -principal,
   as the expect tool also runs it: the items of it that reach code that no
   other test in stage 1 reaches, converted to oxpect. *)

module type S = sig
    val f : unit -> unit
end
[%%expect.type {|
module type S = sig val f : unit -> unit end
|}]

module F (M : S) @ portable = struct
    let g = M.f
end
[%%expect.error {|
File "_", lines 1-2, characters 30-3:
Error: The module is nonportable
         because it contains the value g defined as the expression at file "<phrase_1>", line 1, characters 8-9
         which is nonportable.
       However, the module highlighted is expected to be portable.
|}]

(* CR-someday zqian: this should be allowed *)
module F (M : S @ local) : S @ global = struct include M end
[%%expect.error {|
File "_", line 1, characters 55-56:
Error: The value f in the structure is local
         because it is the value f in the structure at file "<phrase_2>", line 1, characters 55-56
         which is local.
       However, the value f in the structure highlighted is expected to be global
         because it is the value f in the structure at file "<phrase_2>", line 1, characters 47-56
         which is expected to be global
         because modules always need to be allocated on the heap.
|}]

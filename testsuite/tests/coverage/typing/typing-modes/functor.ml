(* TEST
  flags+="-extension mode_alpha";
  oxpect;
*)

(* From testsuite/tests/typing-modes/functor.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type S = sig
    val f : unit -> unit
end
[%%expect.type {|
module type S = sig val f : unit -> unit end
|}]

module F2 (M1 : S @ stateful) : (functor () -> sig end) @ stateless =
  functor () -> struct module M2 = M1 end
[%%expect.error {|
File "_", line 1, characters 10-41:
Error: Signature mismatch:
       Got stateful
         because it closes over the module M1 at file "<phrase_1>", line 1, characters 35-37
         which is stateful.
       However, expected stateless.
|}]

(* Testing modalities on functors in signatures.

   From the syntax documentation, there are two ways to add modalities to module
   declarations in signatures:
   1. `module (M @@ portable) ...` - modality on the name
   2. `module M : ... @@ portable` - modality at the end of the type

   Unlike signatures where modalities are applied deeply to values and then
   reset, functor modalities are kept on [md_modalities] and applied when the
   functor is accessed. *)

(* Test 1: `module (F @@ portable)` syntax - modality on name *)
module type SigWithModalFunctor1 = sig
  module (F @@ portable) : S @ portable -> S @ portable
end
[%%expect.type {|
module type SigWithModalFunctor1 =
  sig module F : S @ portable -> S @ portable @@ portable end
|}]

module TestModalFunctor1 : SigWithModalFunctor1 = struct
  module F (M : S @ portable) = M
end
[%%expect.type {|
module TestModalFunctor1 : SigWithModalFunctor1
|}]

(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-modules/with_module_constraints.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* [with module M = P] gives [M] the strengthened module type of [P], and
   checks it against the original one; [with module M := P] checks the
   strengthened module type of [P] against that of [M]. *)

module type T = sig type t val x : t end
[%%expect.type {|
module type T = sig type t val x : t end
|}]
module P = struct type t = int let x = 1 end
[%%expect.type {|
module P : sig type t = int val x : int end
|}]

module type S11 = sig module M : T @@ portable end with module M = P
[%%expect.error {|
File "_", line 1, characters 18-68:
Error: In this with constraint, the new definition of M
       does not match its original definition in the constrained signature:
       Modules do not match:
         sig type t = int val x : int end
       is not included in
         sig type t val x : t @@ portable end
       Modalities on x do not match:
       The second is portable and the first is not.
|}]

(* TEST
 oxpect;
*)

(* From testsuite/tests/generalized-open/gpr1506.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M = struct
  open struct
    open struct
      module type S = sig
        (* It was decided to not allow this anymore *)
        (* open struct type t = int end val x : t *)
        val x : int
      end
      module M : S = struct let x = 1 end
    end
  end
end
[%%expect.type {|
module M : sig end
|}]

let f () = let open functor(X: sig end) -> struct end in ()
[%%expect.error {|
File "_", line 1, characters 27-53:
Error: This module is not a structure; it has type
       functor (X : sig end) -> sig end
|}]

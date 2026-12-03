(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/with_ghosts.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(** Check that we keep the same structure even after replacing a ghost item *)

module type s = sig
  type top
  and t = private < .. >
  and mid
  and u = private < .. >
  and v
end with type t = private < .. >
    with type u = private < .. >
[%%expect.type {|
module type s =
  sig
    type top
    and t = private < .. >
    and mid
    and u = private < .. >
    and v
  end
|}]


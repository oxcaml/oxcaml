(* TEST
   include stdlib_upstream_compatible;
   oxpect;
*)

(* From testsuite/tests/typing-layouts-box/box.ml (expect test): the items of it
   that reach code that no other test in stage 1 reaches, converted to oxpect.
   *)

(* Test 36: preliminary testing of boxing primitives *)

(* Incorrect versions of boxing primitives, to test typechecking. *)

(* float *)
open (struct
  external box : float# -> float = "%box_float"
  external unbox : float -> float# = "%unbox_float"
  let box = Obj.magic box
  let unbox = Obj.magic unbox
end : sig
  val box : ('a : any). 'a -> 'a box
  val unbox : ('a : any). 'a box -> 'a
end)
[%%expect.type {|

|}]

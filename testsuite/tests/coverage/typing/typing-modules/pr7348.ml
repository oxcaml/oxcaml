(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/pr7348.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module F (X : sig type t = private < foo:int; ..> val x : t end) = struct
  let x : < foo: int; ..> = X.x
end
[%%expect.type {|
module F :
  functor (X : sig type t = private < foo : int; .. > val x : t end) ->
    sig val x : X.t end
|}]



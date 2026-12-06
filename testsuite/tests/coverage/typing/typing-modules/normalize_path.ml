(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/normalize_path.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module X = struct

  module B = List

  exception B of {x:int}
end
[%%expect.type {|
module X : sig module B = List exception B of { x : int; } end
|}]

let _ = X.B {x=2}
[%%expect.type {|

|}]
;;


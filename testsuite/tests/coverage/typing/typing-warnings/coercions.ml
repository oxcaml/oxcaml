(* TEST
 flags = " -w +A -strict-sequence ";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/typing-warnings/coercions.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* example of non-ground coercion *)
module Test1 = struct
  type t = private int
  let f x = let y = if true then x else (x:t) in (y :> int)
end
[%%expect.type {|
module Test1 : sig type t = private int val f : t -> int end
|}]

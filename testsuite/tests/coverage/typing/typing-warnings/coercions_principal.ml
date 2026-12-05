(* TEST
 flags = " -w +A -strict-sequence ";
 flags += " -w -70";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-warnings/coercions.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* comment 9644 of PR#6000 *)

module Test1 = struct
  type t = private int
  let f x = let y = if true then x else (x:t) in (y :> int)
end
[%%expect.warn {|
File "_", line 2, characters 49-59:
Warning 18 [not-principal]: this ground coercion is not principal.
|}]
[%%expect.type {|
module Test1 : sig type t = private int val f : t -> int end
|}]

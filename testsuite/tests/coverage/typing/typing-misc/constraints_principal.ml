(* TEST
   flags = "-i-variance";
   flags += " -principal";
   oxpect;
*)

(* From testsuite/tests/typing-misc/constraints.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module PR6505a = struct
  type 'o is_an_object = < .. > as 'o
  type ('k,'l) abs = 'l constraint 'k = 'l is_an_object
  let y : ('o, 'o) abs = object end
end
[%%expect.type {|
module PR6505a :
  sig
    type !'o is_an_object = 'o constraint 'o = < .. >
    type (!'a, !'b) abs = 'b constraint 'a = 'b is_an_object
      constraint 'b = < .. >
    val y : (<  >, <  >) abs
  end
|}]

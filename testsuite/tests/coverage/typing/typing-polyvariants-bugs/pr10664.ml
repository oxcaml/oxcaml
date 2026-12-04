(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-polyvariants-bugs/pr10664.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, converted
   to oxpect. *)

class idfunc =
  object
    method id : 'ab. ([< `A | `B ] as 'ab) -> 'ab = fun x -> x
  end

(* TEST
 oxpect;
*)

(* From testsuite/tests/basic/sets.ml: the items of it that reach code in
   typing/ that no other coverage test reaches, converted to oxpect. *)

module IntSet = Set.Make(struct type t = int let compare x y = x-y end)

module PowerSet(BaseSet: Set.S)
               (SetOrd: functor(S: Set.S) -> Set.OrderedType) =
  Set.Make(SetOrd(BaseSet))

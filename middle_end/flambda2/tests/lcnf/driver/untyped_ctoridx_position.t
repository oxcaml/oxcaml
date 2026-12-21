When a constructor index is rejected in a function of Lean's library that
Lean specialised for a declaration of the program, the message gives the
position of that declaration, which the user can change.

  $ cat > Indexplace.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > 
  > unsafe def tags {α : Type} (xs : List α) : List Nat :=
  >   xs.map fun x => getObjTagNat x
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexplace.lean > compile.log 2>&1
  [2]
  $ grep -o -F "Indexplace.lean:3:0: module Indexplace, declaration \
  > List.mapTR.loop._at_.tags.spec_0._redArg: cannot compile a constructor \
  > index" compile.log
  Indexplace.lean:3:0: module Indexplace, declaration List.mapTR.loop._at_.tags.spec_0._redArg: cannot compile a constructor index

The comparison that allows a declaration to be exported from the rerun
(refines) compares the code of a join point of the rerun at each jump to
it. Where each match of a chain depends on the result of the match before
it, the work doubles with each match. A chain of four matches is compared,
and the program prints what Lean's prints. The comparison of a chain of
sixteen is abandoned, and the declaration is rejected.

  $ for size in 4 16; do
  >   {
  >     cat <<'END'
  > inductive P where | a | b (n : Nat) | c
  > inductive Q where | a (n : Nat) | b | c
  > inductive Tag where | p | q
  > def Tag.type : Tag → Type
  >   | .p => P
  >   | .q => Q
  > structure Dyn where
  >   tag : Tag
  >   val : tag.type
  > @[noinline] def toDyn (i : Nat) : Dyn :=
  >   if i == 1 then ⟨.p, .c⟩ else ⟨.q, .b⟩
  > @[noinline] def chain (b : Bool) (x y : Dyn) (n : Nat) : Nat :=
  >   let go (z : Dyn) : Nat :=
  >     let n1 := match z with
  >       | ⟨.p, v⟩ => P.ctorIdx v
  >       | ⟨.q, v⟩ => Q.ctorIdx v
  > END
  >     i=2
  >     while [ "$i" -le "$size" ]; do
  >       echo "    let n$i := match toDyn n$((i - 1)) with"
  >       echo "      | ⟨.p, v⟩ => P.ctorIdx v"
  >       echo "      | ⟨.q, v⟩ => Q.ctorIdx v"
  >       i=$((i + 1))
  >     done
  >     echo "    n$size + n"
  >     echo "  if b then go x else go y"
  >     echo "def main : IO Unit :="
  >     echo "  IO.println (chain false ⟨.p, .c⟩ ⟨.q, .b⟩ 3)"
  >   } > "Indexchain$size.lean"
  > done
  $ ocamlopt_lean -O3 -I _lean -c Indexchain4.lean
  $ ocamlopt_lean -O3 -I _lean Indexchain4.cmx -o indexchain4.exe
  $ ./indexchain4.exe
  5
  $ ocamlopt_lean -O3 -I _lean -c Indexchain16.lean > indexchain16.log 2>&1
  [2]
  $ grep -o -F 'was abandoned after' indexchain16.log
  was abandoned after

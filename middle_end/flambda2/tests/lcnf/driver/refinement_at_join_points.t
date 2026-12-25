A declaration is exported from the rerun of Lean's mono passes only if the
code of the rerun is the stored code with more matches (refines in
lean/tools/LcnfExport/Rerun.lean). The check gives that comparison three
pairs of declarations, since no program is known for which Lean produces
the first two. In the first, the two alternatives of an added match use the
parameters of a join point in two different orders. In the second, a join
point of the rerun is entered with an argument that the stored code does
not have. Neither is a refinement. The third is the second with the same
argument at every jump, and is one.

  $ echo 'def refineProbe : Nat := 1' > Refineprobe.lean

This compiles the modules of the exporter into the Lean directory.

  $ ocamlopt_lean -O3 -I _lean -c Refineprobe.lean
  $ cat > Refines.lean <<'END'
  > import LcnfExport.Rerun
  > open Lean Compiler LCNF LcnfExport.Rerun
  > def v (n : Name) : FVarId := ⟨n⟩
  > def boolean := mkConst ``Bool
  > def nat := mkConst ``Nat
  > def opt := mkApp (mkConst ``Option) nat
  > def p (n : Name) (t : Expr := nat) : Param .pure := ⟨v n, n, t, false⟩
  > def arr (a b : Expr) : Expr := .forallE .anonymous a b .default
  > def ifTest (k l : Code .pure) : Code .pure :=
  >   .cases ⟨``Bool, nat, v `test,
  >     #[.alt ``Bool.false #[] k, .alt ``Bool.true #[] l]⟩
  > def sub (z a c : Name) : Code .pure :=
  >   .let ⟨v z, z, nat, .const ``Nat.sub [] #[.fvar (v a), .fvar (v c)]⟩
  >     (.return (v z))
  > def decl (name : Name) (type : Expr) (params : Array (Param .pure))
  >     (c : Code .pure) : Decl .pure :=
  >   { name, levelParams := [], type, params, inlineAttr? := none,
  >     value := .code c }
  > def swapped (rerun : Bool) : Decl .pure :=
  >   let body : Code .pure :=
  >     if rerun then ifTest (sub `a `left `right) (sub `b `right `left)
  >     else sub `c `left `right
  >   let jump : Code .pure :=
  >     if rerun then .jmp (v `j) #[.fvar (v `x), .fvar (v `y)]
  >     else .jmp (v `j) #[.fvar (v `y), .fvar (v `x)]
  >   let j : FunDecl .pure :=
  >     ⟨v `j, `j, #[p `left, p `right], arr nat (arr nat nat), body⟩
  >   decl `swapped (arr boolean (arr nat (arr nat nat)))
  >     #[p `test boolean, p `x, p `y] (.jp j jump)
  > def entered (other : Name) (rerun : Bool) : Decl .pure :=
  >   let jump (n : Name) : Code .pure := .jmp (v `j) #[.fvar (v n)]
  >   let stored := ifTest (sub `a `x `k) (sub `b `x `k)
  >   let j : FunDecl .pure := ⟨v `j, `j, #[p `n], arr nat nat, sub `c `n `k⟩
  >   let added : Code .pure := .jp j <| .cases ⟨``Option, nat, v `o, #[
  >     .alt ``Option.none #[] (ifTest (jump `x) (jump `x)),
  >     .alt ``Option.some #[p `field] (ifTest (jump `x) (jump other))]⟩
  >   decl `entered (arr boolean (arr nat (arr nat (arr opt nat))))
  >     #[p `test boolean, p `x, p `k, p `o opt]
  >     (if rerun then added else stored)
  > def main : IO UInt32 := do
  >   let refined (f : Bool → Decl .pure) : Bool :=
  >     (refines {} {} (f true) (f false) #[]).toBool
  >   let results := [refined swapped, refined (entered `field),
  >     refined (entered `x)]
  >   IO.println s!"refinements: {results}"
  >   return if results == [false, false, true] then 0 else 1
  > END
  $ LEAN_PATH=_lean "${LEAN:-lean}" --run Refines.lean > refines.log 2>&1
  $ grep -o -F 'refinements: [false, false, true]' refines.log
  refinements: [false, false, true]

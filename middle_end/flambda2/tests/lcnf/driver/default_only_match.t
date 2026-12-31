A match whose only alternative is a default is exported as the code of that
alternative. No program is known in which Lean's compiler leaves such a
match, so the check gives one to the function of the exporter that writes
code.

  $ echo 'def defaultProbe : Nat := 1' > Defaultprobe.lean

This compiles the modules of the exporter into the Lean directory.

  $ ocamlopt_lean -O3 -I _lean -c Defaultprobe.lean
  $ cat > Defaultonly.lean <<'END'
  > import LcnfExport.ToSexp
  > open Lean Compiler LCNF LcnfExport
  > def main : IO UInt32 := do
  >   let x : FVarId := { name := `x }
  >   let c : Code .impure :=
  >     .cases ⟨`Bool, .const `obj [], x, #[.default (.return x)]⟩
  >   let env ← mkEmptyEnvironment
  >   let act : CoreM Sexp := (code c).run' {}
  >   let (s, _) ← act.toIO { fileName := "", fileMap := default } { env }
  >   if s.render.trimAscii.toString == "(ret 0)" then
  >     IO.println "exported as its default"
  >     return 0
  >   IO.println s!"exported as {s.render}"
  >   return 1
  > END
  $ LEAN_PATH=_lean "${LEAN:-lean}" --run Defaultonly.lean \
  >   > defaultonly.log 2>&1
  $ grep -o -F 'exported as its default' defaultonly.log
  exported as its default

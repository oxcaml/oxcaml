/-! A program whose compilation fills the Lean directory with which each
check of this directory starts (see dune). It uses the modules of Lean's
libraries that most of the checks use. -/

def main : IO Unit := do
  let numbers ← IO.mkRef [1, 2]
  IO.println s!"{← numbers.get}"

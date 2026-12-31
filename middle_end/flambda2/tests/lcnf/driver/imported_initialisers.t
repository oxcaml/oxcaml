A module imported only for the effect of its initialiser must be linked,
and is initialised before the module that imports it. The driver learns
from the .lcnf file of an imported module whether the module has
initialisers. A compilation fails if that file is missing, since the
module would otherwise not be linked from an archive.

  $ echo 'initialize seen : IO.Ref (List String) ← IO.mkRef []' > Seen.lean
  $ printf 'import Seen\ninitialize seen.modify ("one" :: ·)\n' > Seenone.lean
  $ cat > Seenmain.lean <<END
  > import Seen
  > import Seenone
  > def main : IO Unit := do IO.println (← seen.get)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Seen.lean
  $ ocamlopt_lean -O3 -I _lean -c Seenone.lean
  $ ocamlopt_lean -O3 -I _lean -c Seenmain.lean
  $ ocamlopt_lean -O3 -I _lean Seen.cmx Seenone.cmx Seenmain.cmx -o seen.exe
  $ ./seen.exe
  [one]
  $ ocamlopt_lean -O3 -I _lean Seen.cmx Seenmain.cmx -o seen.exe \
  >   > link.log 2>&1
  [2]
  $ grep -o 'No implementations provided' link.log
  No implementations provided
  $ mv _lean/Seenone.lcnf Seenone.lcnf.kept
  $ ocamlopt_lean -O3 -I _lean -c Seenmain.lean > compile.log 2>&1
  [2]
  $ grep -o 'Seenone.lcnf, a file of the Lean unit Seenone, is missing' \
  >   compile.log
  Seenone.lcnf, a file of the Lean unit Seenone, is missing
  $ mv Seenone.lcnf.kept _lean/Seenone.lcnf
  $ ocamlopt_lean -O3 -I _lean -c Seenmain.lean

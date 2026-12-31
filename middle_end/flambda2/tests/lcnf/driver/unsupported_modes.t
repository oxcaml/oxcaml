Modes of compilation that the driver does not support for a Lean or LCNF
file are rejected before anything is run or written.

  $ echo 'def value : Nat := 123' > Unsupported.lean
  $ ocamlopt_lean -O3 -I _lean -i -c Unsupported.lean > interface.log 2>&1
  [2]
  $ grep -o -F 'Unsupported.lean: -i is not supported for Lean files' \
  >   interface.log
  Unsupported.lean: -i is not supported for Lean files
  $ ocamlopt_lean -O3 -I _lean -stop-after typing -c Unsupported.lean \
  >   > typing.log 2>&1
  [2]
  $ grep -o -F 'Unsupported.lean: -stop-after typing is not supported' \
  >   typing.log
  Unsupported.lean: -stop-after typing is not supported
  $ ocamlopt_lean -O3 -I _lean -Oclassic -c Unsupported.lean \
  >   > classic.log 2>&1
  [2]
  $ grep -o -F 'Unsupported.lean: Lean files cannot be compiled in classic' \
  >   classic.log
  Unsupported.lean: Lean files cannot be compiled in classic
  $ find _lean -name 'Unsupported.*'
  $ ocamlopt_lean -O3 -I _lean -c Unsupported.lean
  $ cp _lean/Unsupported.lcnf .
  $ ocamlopt_lean -O3 -I _lean -stop-after typing -c Unsupported.lcnf \
  >   > lcnf.log 2>&1
  [2]
  $ grep -o -F -e '-stop-after typing is not supported for LCNF files' \
  >   lcnf.log
  -stop-after typing is not supported for LCNF files

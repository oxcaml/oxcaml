Every function that a module of Init, Std, Lean or Lake declares with
@[extern "name"] is exported as a function of Lean's own libraries, (extern
"name" lean), which the compiler takes for a primitive of Lean's runtime
whatever its name. A function exported as (extern "name") is taken for a C
function of the program unless its name is that of a primitive.

The Lean program applies the exporter's own functions. It prints the form
that the exporter writes for each such function that its module exports,
and the name of each module of the four libraries that the exporter does
not recognise as one of Lean's own. The second part covers the functions
that a module does not export, such as the one that Lake declares. Finding
fewer than 500 functions (there are about 1,100) is reported too, so that a
change in Lean's attributes does not make the check vacuous.

  $ echo 'def main : IO Unit := pure ()' > Externsfirst.lean

The exporter's modules are compiled into the Lean directory.

  $ ocamlopt_lean -O3 -I _lean -c Externsfirst.lean
  $ cat > Externforms.lean <<'END'
  > import LcnfExport.ToSexp
  > import Lean
  > open Lean
  > def main : IO Unit := do
  >   initSearchPath (← findSysroot)
  >   let roots := #[`Init, `Std, `Lean, `Lake].map fun m => { module := m }
  >   let env ← importModules roots {}
  >   for idx in [0:env.header.moduleNames.size] do
  >     let module := env.header.moduleNames[idx]!
  >     let lean ← LcnfExport.inLeanLibrary module
  >     if !lean then IO.println s!"not one of Lean's own modules: {module}"
  >     for (declaration, data) in externAttr.ext.getModuleEntries env idx do
  >       if (getExternEntryFor data `c) matches some (.standard ..) then
  >         let form := (LcnfExport.externName data lean).render
  >         IO.println s!"{form.trimAscii} {module} {declaration}"
  > END
  $ PATH="$(dirname "${LEAN:-lean}"):$PATH" LEAN_PATH=_lean \
  >   "${LEAN:-lean}" --run Externforms.lean > externforms.out
  $ count=$(wc -l < externforms.out)
  $ test "$count" -ge 500

A line that is printed here is a module or a function that is not exported
as one of Lean's own libraries.

  $ grep -v -E '^\(extern "[^"]*" lean\) ' externforms.out
  [1]

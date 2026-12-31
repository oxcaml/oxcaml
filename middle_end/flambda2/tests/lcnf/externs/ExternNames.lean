/- Prints the functions that the modules of Lean's library declare, for the
check of the functions that the Lean runtime lacks (see dune). The output has
a line "extern FUNCTION MODULE DECLARATION" for each declaration with a C
function, and a line "export NAME" for each exported declaration. The modules
are those that Init and Std import. -/

import Lean
open Lean
def main : IO Unit := do
  initSearchPath (← getBuildDir)
  let env ← importModules #[{ module := `Init }, { module := `Std }] {}
    (loadExts := false)
  for idx in [0:env.header.moduleNames.size] do
    let module := env.header.moduleNames[idx]!
    for (declaration, data) in externAttr.ext.getModuleEntries env idx do
      if let some (.standard _ function) := getExternEntryFor data `c then
        IO.println
          s!"extern {function} {module} {privateToUserName declaration}"
    for (_, name) in exportAttr.ext.getModuleEntries env idx do
      IO.println s!"export {name.toString (escape := false)}"

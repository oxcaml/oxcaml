runtimeExports in LcnfExport/ExportModule.lean lists exactly those
functions of Lean_runtime whose name is one under which a declaration of
Lean's libraries is exported (@[export name]). For these functions, the
runtime is called instead of the Lean declaration.

  $ cat > Exportnames.lean <<'END'
  > import Lean
  > open Lean
  > def main : IO Unit := do
  >   initSearchPath (← findSysroot)
  >   let env ← importModules #[{ module := `Lean }] {} (loadExts := false)
  >   for idx in [0:env.header.moduleNames.size] do
  >     for (_, n) in exportAttr.ext.getModuleEntries env idx do
  >       IO.println (n.toString (escape := false))
  > END
  $ lean=${LEAN:-lean}
  $ PATH="$(dirname "$lean"):$PATH" "$lean" --run Exportnames.lean \
  >   > exportnames.out
  $ sort -u exportnames.out > exported.names
  $ echo 'include Lean_runtime' > runtime_interface.ml
  $ ocamlopt_lean -i runtime_interface.ml > runtime_interface.txt
  $ grep -oE '^(val|external) lean_[a-z0-9_]*' runtime_interface.txt \
  >   | awk '{ print $2 }' | sort -u > runtime.names
  $ comm -12 exported.names runtime.names > expected.names
  $ sed -n '/^def runtimeExports/,/]$/p' \
  >   ../../../../../lean/tools/LcnfExport/ExportModule.lean \
  >   | grep -o '"lean_[a-z0-9_]*"' | tr -d '"' | sort > listed.names
  $ diff expected.names listed.names

/-
                                OxCaml
                             Jane Street

                          Apache License 2.0

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Parts of this file are derived from Lean 4, which is
  Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or its
  affiliates, and other contributors, and is released under the Apache
  License, Version 2.0. Those parts have been modified.

  Licensed under the Apache License, Version 2.0 (the "License"); you may
  not use this file except in compliance with the License. You may obtain a
  copy of the License in the file LICENSE in this directory, or at

      http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
  WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
  License for the specific language governing permissions and limitations
  under the License.
-/

import LcnfExport.ImportClosure
import Lean

/-!
Dumps the code of a Lean module, and of everything it depends on, as
s-expressions that `ocamlopt` translates into Flambda 2.

The code is taken from the end of the mono phase of the Lean compiler, which
is after lambda lifting. The closed terms that Lean's `extractClosed` pass
moved out of the declarations are moved out of that code again, and the code
is then put through Lean's own `toImpure` and `explicitBoxing` passes. Lean
therefore decides which closed terms are computed once, as well as
constructor layouts and boxing. The closed terms of `main` are the
exception: they stay in `main` (see `lower`). No reference counting has been
inserted at that point.

A floating-point number that Lean's library computes from literals is
computed here, by that library, and written out as a literal.

The file ends with a table of the inductive types whose constructors the code
mentions. The table lists the constructors of each type in Lean's order, with
Lean's layouts. The code refers to constructors by name, and the translator
decides how they are numbered at run time.

A second file, UNIT.lean-deps, lists the modules on which the unit of the
module depends, then describes the OxCaml interface of the module (see
LcnfInterface.lean), from which `ocamlopt` writes the interface. The
interface has one value for each declaration marked `root`, in the order in
which these declarations appear in the output. A third file describes how a
program runs the module's `main` (see `entryPoint` in LcnfInterface.lean), or
records that the module has none.

Usage: lean --run LcnfExport.lean MODULE OUTPUT.lcnf
       lean --run LcnfExport.lean --closure DIR [--imports] MODULE...
       lean --run LcnfExport.lean --only OUTPUT.lcnf --olean FILE
         --library DIR [--known DIR]... MODULE
       lean --run LcnfExport.lean --check-index-types [--verbose] MODULE...

Each form can start with --allow-unsafe-casts, with which neither the casts
nor the proofs of the exported modules are checked (see LcnfExport/Casts.lean
and LcnfExport/Proofs.lean).

LEAN_PATH must contain the directory of MODULE.olean and the directory in
which the modules that this file imports (`LcnfInterface` and `LcnfExport.*`)
are compiled. Each MODULE is loaded from the file that Lean finds for its
name in LEAN_PATH. Only the third form checks which file that is. The first
form also writes OUTPUT.lean-deps and
OUTPUT.lean-main. The second form writes UNIT.lcnf, UNIT.lean-main and
UNIT.lean-deps for each module needed, and DIR/ORDER. With --imports, the
modules needed include all those that the named modules import at run time
(not with meta import), directly or indirectly. With one MODULE and without
--imports, the second form also writes DIR/UNIT.lean-loaded for MODULE: the
modules that Lean loaded for it and found in DIR, other than the exporter's
own. It fails if Lean found outside DIR a module whose unit has the record of
the driver (UNIT.lean-user) in DIR. The third form writes
OUTPUT.lean-main and OUTPUT.lean-deps for MODULE only. FILE is the `.olean`
file of MODULE that the caller has compiled. The form fails if the file that
Lean finds for MODULE in LEAN_PATH is another file. It also fails
unless every module that MODULE needs has its UNIT.lean-deps in the library
or in one of the known directories, and if a known directory that Lean
searched before it found a module has the record of the driver for the unit
of that module. The fourth form exports nothing. It
checks that every constructor index of the modules named, and of those that
they import, has a type (see LcnfExport/Rerun.lean), and prints the
declarations for which this fails.
-/

open Lean Compiler LCNF
open LcnfInterface

/-- What to export, and where: see the usage at the top. -/
inductive Mode where
  | single (modName : Name) (out : String)
  | closure (dir : String) (imports : Bool) (modNames : List Name)
  | only (out olean library : String) (known : List String) (modName : Name)
  | check (verbose : Bool) (modNames : List Name)

/-- The modules named on the command line, which the exporter imports. -/
def Mode.modNames : Mode → List Name
  | .single m _ | .only _ _ _ _ m => [m]
  | .closure _ _ ms | .check _ ms => ms

/-- The name of a module from its components separated by dots, as the driver
writes it. Each component is a string, even one made only of digits, as in
the name that Lean derives from the path of a file. -/
def moduleName (s : String) : Name :=
  (s.splitOn ".").foldl Name.mkStr .anonymous

/-- The `--known DIR` options, then the module. -/
def parseKnown : List String → Option (List String × String)
  | "--known" :: dir :: rest =>
    (parseKnown rest).map fun (known, m) => (dir :: known, m)
  | [m] => some ([], m)
  | _ => none

/-- The mode given by the command line. -/
def parseArgs : List String → Option Mode
  | "--closure" :: dir :: "--imports" :: mods@(_ :: _) =>
    some (.closure dir true (mods.map moduleName))
  | "--closure" :: dir :: mods@(m :: _) =>
    if m == "--imports" then none
    else some (.closure dir false (mods.map moduleName))
  | "--only" :: out :: "--olean" :: olean :: "--library" :: library :: rest =>
    (parseKnown rest).map fun (known, m) =>
      .only out olean library known (moduleName m)
  | "--check-index-types" :: "--verbose" :: mods@(_ :: _) =>
    some (.check true (mods.map moduleName))
  | "--check-index-types" :: mods@(_ :: _) =>
    some (.check false (mods.map moduleName))
  | "--closure" :: _ | "--only" :: _ | "--check-index-types" :: _ => none
  | [modName, out] => some (.single (moduleName modName) out)
  | _ => none

def main (args : List String) : IO UInt32 := do
  let allowCasts := args.head? == some LcnfExport.allowCastsArg
  let args := if allowCasts then args.tail else args
  let some mode := parseArgs args
    | IO.eprintln s!"LcnfExport: expected MODULE OUTPUT.lcnf, \
        --closure DIR [--imports] MODULE [MODULE ...] or --only OUTPUT.lcnf \
        --olean FILE --library DIR [--known DIR]... MODULE or \
        --check-index-types [--verbose] MODULE [MODULE ...]; \
        got {" ".intercalate args}"
      return 1
  let modNames := mode.modNames
  let imports := modNames.toArray.map fun m => { module := m : Import }
  let env? ←
    try
      -- No initialiser is run, because the export must not run code that
      -- compiling the module with Lean would not run. (Under `module`, Lean
      -- does not even run the initialisers of the modules imported for run
      -- time.) The state of Lean's environment extensions is built from the
      -- imported entries as `importModules (loadExts := true)` builds it,
      -- except that the `init` declarations are not run. The extensions
      -- declared by imported modules are therefore not registered, and the
      -- export reads none of them. The state of the pass manager is not
      -- built either, since that would run the installers of compiler passes
      -- (`@[cpass]`), which are code of the user's modules. Those passes are
      -- therefore not applied.
      initSearchPath (← getBuildDir)
      let mut env ← importModules imports {}
      for ext in ← persistentEnvExtensionsRef.get do
        if ext.name == `Lean.Compiler.LCNF.passManagerExt then continue
        let old := ext.toEnvExtension.getState (asyncMode := .sync) env
        let state ← ext.addImportedFn old.importedEntries { env, opts := {} }
        env := ext.toEnvExtension.setState (asyncMode := .sync)
          (log := .unlogged) env { old with state }
      pure (some env)
    catch e =>
      IO.eprintln s!"LcnfExport: while importing \
        {" ".intercalate (modNames.map toString)} for export: {e}"
      pure none
  let some env := env? | return 1
  let ctx : Core.Context :=
    { fileName := "<lcnf-export>", fileMap := default, maxHeartbeats := 0,
      options := ({} : Options).setBool LcnfExport.allowCastsName allowCasts }
  let act : LcnfExport.ExportM Unit :=
    match mode with
    | .closure dir imports modNames => do
      let roots ←
        if imports then LcnfExport.withImports modNames else pure modNames
      let order ← LcnfExport.exportClosure dir roots
      IO.FS.writeFile (System.FilePath.mk dir / "ORDER")
        ("\n".intercalate order.toList ++ "\n")
      match imports, modNames with
      | false, [m] => LcnfExport.writeLoaded dir m
      | _, _ => pure ()
    | .only out olean library known m =>
      LcnfExport.exportOnly out olean library (known.map System.FilePath.mk) m
    | .single m out => do
      let (used, description) ← LcnfExport.exportModule m out
      LcnfExport.writeDeps (System.FilePath.mk out |>.withExtension "lean-deps")
        used description
    | .check verbose _ => do
      if !(← LcnfExport.checkIndexTypes verbose) then
        throwError "the rerun of Lean's mono passes does not give a type to \
          every constructor index"
  let stage :=
    match mode with
    | .closure dir .. => s!"while exporting into {dir}"
    | .check .. => "while checking the types of constructor indices"
    | .only out _ _ _ m | .single m out => s!"while exporting {m} into {out}"
  match ← ((act.run' {}).run ctx { env }).toBaseIO with
  | .ok _ => return 0
  | .error e =>
    IO.eprintln s!"LcnfExport: {stage}: {← e.toMessageData.toString}"
    return 1

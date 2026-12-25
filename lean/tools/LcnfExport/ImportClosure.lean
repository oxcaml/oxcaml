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

import LcnfExport.ExportModule
import Lean

/-!
The export of the modules that a set of modules needs, and the checks of the
names of their units.
-/

open Lean Compiler LCNF
open LcnfInterface

namespace LcnfExport

/-- Units that the unit of a Lean module must not replace, other than those
of the Lean runtime. These are the units of OxCaml's libraries that every
program contains or that the runtime uses, and `Obj`, which OxCaml code names
without the prefix `Stdlib`. The generated interfaces name units of the
runtime (`Lean_types` and `Lean_value`), which `checkUnitName` recognises by
their prefix. -/
def reservedUnits : List String :=
  ["Obj", "Stdlib", "Std_exit", "Unix", "UnixLabels"]

/-- Fails if the unit of a module cannot be compiled or linked. This is the
case if its name is not a valid OxCaml module name, or if it is the name of a
unit of OxCaml's libraries or of the Lean runtime (`Lean_types`,
`Lean_runtime`, ...). It is also the case if the unit could be that of
another module. The name of a unit joins the components of the name of its
module with two underscores (see `unitName`). Two modules therefore have
different units, up to the case of letters, provided that no component
starts or ends with an underscore or contains two consecutive ones. -/
def checkUnitName (modName : Name) : CoreM Unit := do
  let unit := unitName modName
  let isIdent := unit.front.isUpper && unit.front.toNat < 128
    && unit.all fun c =>
      (c.isAlphanum && c.toNat < 128) || c == '_' || c == '\''
  if !isIdent then
    throwError "module {modName} maps to the OxCaml unit {unit}; expected \
      an ASCII letter, then letters, digits, underscores or apostrophes: \
      rename the module"
  let isAmbiguous := modName.components.any fun component =>
    let s := component.toString (escape := false)
    s.startsWith "_" || s.endsWith "_" || (s.splitOn "__").length > 1
  if isAmbiguous then
    throwError "module {modName} maps to the OxCaml unit {unit}, which could \
      also be the unit of another module; expected no component that starts \
      or ends with an underscore or contains two consecutive underscores: \
      rename the module"
  let isRuntime := unit.startsWith "Lean_" && !unit.startsWith "Lean__"
  if reservedUnits.contains unit || unit.startsWith "Stdlib__" || isRuntime
      || unit.startsWith "Camlinternal" then
    throwError "module {modName} maps to the OxCaml unit {unit}, a name \
      reserved for OxCaml's libraries and the Lean runtime (Stdlib, Unix, \
      Lean_..., ...): rename the module"

/-- Fails because the modules `m'` and `m`, whose units have the same name up
to the case of letters, cannot both be compiled. -/
def sameUnitError (m' m : Name) : CoreM α :=
  if unitName m' == unitName m then
    throwError "modules {m'} and {m} both map to the OxCaml unit \
      {unitName m}: rename one of them"
  else
    throwError "modules {m'} (unit {unitName m'}) and {m} (unit {unitName m}) \
      would have files of the same name on a case-insensitive file system: \
      rename one of them"

structure ClosureState where
  /-- The modules visited, indexed by the names of their units in lower case,
  since files whose names differ only in case can be the same file. -/
  units : Std.HashMap String Name := {}
  /-- The units all of whose dependencies have been visited, in the order in
  which this happened. -/
  order : Array String := #[]

/-- Exports the given modules, and every module on which their units depend
transitively, into a directory as `UNIT.lcnf`. `UNIT.lean-deps` lists the
modules on which a unit depends, as returned by `exportModule`, then
describes its interface. A module is skipped if this file already exists.
Returns the units needed, in an order in which they can be compiled and
linked. In this order, the modules that have initialisers are in the order
in which Lean initialises them. -/
partial def exportClosure (dir : System.FilePath) (roots : List Name) :
    ExportM (Array String) := do
  let rec visit (m : Name) : StateT ClosureState ExportM Unit := do
    let unit := unitName m
    match (← get).units[unit.toLower]? with
    | some m' => if m' == m then return else sameUnitError m' m
    | none => pure ()
    checkUnitName m
    modify fun s => { s with units := s.units.insert unit.toLower m }
    let deps := dir / s!"{unit}.lean-deps"
    let used ←
      if ← deps.pathExists then readDeps deps
      else
        let (used, description) ← exportModule m (dir / s!"{unit}.lcnf")
        writeDeps deps used description
        pure used
    for d in used do
      if !d.isAnonymous then visit d
    modify fun s => { s with order := s.order.push unit }
  let ((), state) ← (roots.forM visit).run {}
  return state.order

/-- The given modules and all those that they import at run time, directly
or indirectly, sorted by name. Modules imported with `meta import` are
excluded, since Lean only needs them to compile the modules that import them
(see `initImports`). -/
def withImports (modNames : List Name) : CoreM (List Name) := do
  let env ← getEnv
  let mut indices : Std.HashSet Nat := {}
  for m in modNames do
    match env.getModuleIdx? m with
    | some idx => indices := addImports env (withMeta := false) idx indices
    | none => throwError "module {m} is not loaded"
  let names := indices.toList.filterMap fun i => env.header.moduleNames[i]?
  return (names.toArray.qsort Name.lt).toList

/-- Fails unless the module `m`, which the exporter has imported by name, was
loaded from the file `olean`. Lean loads a module from the file that
`findOLean` returns for its name, which depends on the search path. The two
paths are compared with symbolic links resolved. For a file under `module`,
Lean reads four more files, whose paths it derives from the path that
`findOLean` returns, before links are resolved (see
`readModuleDataPartsOfMod` and `readIRPartsOfMod` in Lean's
Environment.lean). Each of these that exists beside either file must
therefore be the same file beside the other. The path found can be a link to
`olean` in a directory that has the other files of another compilation. -/
def checkLoadedFrom (m : Name) (olean : System.FilePath) : CoreM Unit := do
  let found ← findOLean m
  let real (path : System.FilePath) : IO System.FilePath :=
    try IO.FS.realPath path catch _ => pure path
  if (← real found) != (← real olean) then
    throwError "module {m} was compiled into {olean}, but Lean finds the \
      module of that name at {found}, which comes first in its search path. \
      The export would be that of another compilation of the module. Remove \
      {found}, or remove its directory from the directories of -I."
  let beside (base : System.FilePath) : List System.FilePath :=
    [base.addExtension "server", base.addExtension "private",
     base.withExtension "ir.sig", base.withExtension "ir"]
  for (read, compiled) in (beside found).zip (beside olean) do
    if (← read.pathExists) || (← compiled.pathExists) then
      if (← real read) != (← real compiled) then
        throwError "module {m} was compiled into {olean}. Lean finds the \
          module of that name at {found}, which is the same file, and reads \
          {read} beside it, which is not {compiled}. The export would have \
          code of another compilation of the module. Remove {found}, or \
          remove its directory from the directories of -I."

/-- The units that have a record of the driver in `dir`, each with a
lower-case first letter, and the path of the record of each. The record of a
unit is `UNIT.lean-user`, or that name with a lower-case first letter. The
driver writes it when the compilation of the module of the unit starts, and
completes it when the compilation ends. A directory that has the record of a
unit is therefore one into which the driver has compiled the module, or has
started to. The path has the name of the file as `dir` lists it, also on a
file system that ignores case. If `dir` has both names, the path is that of
`UNIT.lean-user`. -/
def recordedUnits (dir : System.FilePath) :
    IO (Std.HashMap String System.FilePath) := do
  let entries ← try dir.readDir catch _ => pure #[]
  let mut units : Std.HashMap String System.FilePath := {}
  for entry in entries do
    let file := System.FilePath.mk entry.fileName
    if file.extension == some "lean-user" then
      if let some unit := file.fileStem then
        let lower := unit.decapitalize
        units :=
          if unit == lower then units.insertIfNew lower entry.path
          else units.insert lower entry.path
  return units

/-- The module whose name differs from that of `m` only in the case of its
first letter. The two modules have the same unit, and no third module has
it (see `checkUnitName`). -/
def moduleOfSameUnit (m : Name) : Name :=
  match m.components.map (·.toString (escape := false)) with
  | [] => m
  | first :: rest =>
    let other :=
      if first == first.capitalize then first.decapitalize
      else first.capitalize
    (other :: rest).foldl Name.mkStr .anonymous

/-- The record in `dir` which shows that the driver has compiled the module
`d` into it, or has started to: that of the unit of `d` in `recorded`, the
result of `recordedUnits` for `dir`. A record does not name its module. It is
taken to be that of the other module of the same unit if `dir` has the
`.olean` file of that module, and the result is then `none`. -/
def recordOf? (dir : System.FilePath)
    (recorded : Std.HashMap String System.FilePath) (d : Name) :
    IO (Option System.FilePath) := do
  let some record := recorded[(unitName d).decapitalize]? | return none
  if ← (modToFilePath dir (moduleOfSameUnit d) "olean").pathExists then
    return none
  return some record

/-- Whether `path` is a symbolic link to a file that does not exist. -/
def isDanglingLink (path : System.FilePath) : IO Bool := do
  let isLink ←
    try (·.type == .symlink) <$> path.symlinkMetadata catch _ => pure false
  return isLink && !(← path.pathExists)

/-- Fails because Lean did not find the module `d`, which `m` imports, in
`dir`, although `evidence` shows that the driver has compiled a module of
that name into `dir`, or has started to. `olean` is the file that Lean found.
The module that Lean loaded is then another module than the last complete
compilation of the user's module: a module of the same name in a directory
that Lean searches later, such as a module of the toolchain. -/
def loadedElsewhereError (m d : Name) (olean : Option System.FilePath)
    (dir evidence : System.FilePath) : CoreM α :=
  throwError "module {m} imports the module {d}, which Lean found at \
    {olean.getD ""} and not in {dir}, although {evidence} shows that \
    ocamlopt has compiled a module of that name there, or has started to. \
    The last compilation of that module did not finish, or its files were \
    removed. Compile it again. If the module is no longer compiled there, \
    remove {evidence}."

/-- Exports one module into `out`, with `UNIT.lean-deps` beside it,
regardless of what is already on disk. `olean` is the file of the module that
the caller compiled, from which Lean must have loaded the module (see
`checkLoadedFrom`). Every other module that it imports at
run time or needs must already have been exported, as shown by its
`UNIT.lean-deps` in `library` or in one of `known`. That file must be in only
one of these directories, otherwise Lean and OxCaml could each use a
different copy. The imports are checked as named in the header, since a use
that is optimised away leaves no trace in the set of modules that the module
needs. Fails also if Lean loaded a module from another place than the first
of `known` in which the driver has compiled it, or has started to (see
`loadedElsewhereError`). -/
def exportOnly (out olean library : System.FilePath)
    (known : List System.FilePath) (m : Name) : ExportM Unit := do
  checkUnitName m
  checkLoadedFrom m olean
  let (used, description) ← exportModule m out
  let env ← getEnv
  let imports :=
    match env.getModuleIdx? m with
    | some idx =>
      (moduleImports env idx).filterMap fun i =>
        if i.isMeta then none else some i.module
    | none => #[]
  -- A directory named twice, or by two different paths, is counted once.
  let mut dirs : Array System.FilePath := #[]
  let mut seen : Std.HashSet String := {}
  for dir in library :: known do
    let real ← try (·.toString) <$> IO.FS.realPath dir
      catch _ => pure dir.toString
    unless seen.contains real do
      seen := seen.insert real
      dirs := dirs.push dir
  let mut checked : Std.HashSet Name := {}
  let mut units : Std.HashMap String Name := { (unitName m |>.toLower, m) }
  for d in imports ++ used do
    if d.isAnonymous || checked.contains d then continue
    checked := checked.insert d
    let unit := unitName d
    if let some d' := units[unit.toLower]? then
      if d' != d then sameUnitError d' d
    units := units.insert unit.toLower d
    -- The name of a file of a unit is the name of the unit, or that name with
    -- a lower-case first letter, as for an OxCaml unit.
    let found ← dirs.toList.filterM fun dir =>
      (dir / s!"{unit}.lean-deps").pathExists
        <||> (dir / s!"{unit.decapitalize}.lean-deps").pathExists
    match found with
    | [_] => continue
    | first :: second :: _ =>
      throwError "module {m} imports or needs the module {d}, which is \
        compiled in both {first} and {second} ({unit}.lean-deps is in \
        both): Lean and OxCaml could each use a different one. Keep only one."
    | [] =>
    let olean ← try some <$> findOLean d catch _ => pure none
    let isUsers := olean.any fun olean =>
      known.any fun dir => olean.toString.startsWith s!"{dir}/"
    if isUsers then
      throwError "module {m} needs the module {d}, which was compiled by \
        Lean ({olean.getD ""}) but not by ocamlopt -c: compile it with \
        ocamlopt -c -lean-library {library} first."
    else
      throwError "module {m} needs the module {d}, which is not in the Lean \
        library {library} ({unit}.lean-deps is not there) nor compiled by \
        ocamlopt in a directory given with -I. If it is a module of Lean's \
        libraries, make a library that has it, with -lean-make-library and \
        -lean-modules naming it or a module that imports it; if it is a \
        module of yours, compile it first and name its directory with -I."
  writeDeps (out.withExtension "lean-deps") used description
  -- The user's modules that Lean loaded for the module: those whose `.olean`
  -- file Lean finds in one of `known`. Lean can have inlined all the code of
  -- such a module that the module uses, in which case `used` does not name
  -- it. The driver checks the files of these modules too. Two of them must
  -- not have the same unit, as for the modules checked above.
  let records ← known.mapM fun dir => (recordedUnits dir : ExportM _)
  let mut loaded : Array Name := #[]
  for d in env.header.moduleNames do
    if d == m then continue
    let olean ← try some <$> findOLean d catch _ => pure none
    -- The position in `known` of the directory in which Lean found `d`.
    let found := known.findIdx? fun dir =>
      some (modToFilePath dir d "olean") == olean
    -- Lean searched the directories of `known` in their order, and all of
    -- them before any other place. A directory that it searched before it
    -- found `d` must not show a compilation of `d` by the driver: the record
    -- of the unit or, where the directory is one of links to the files that
    -- manifests list, a link to an `.olean` file that does not exist. Lean
    -- only skips such a link for a module whose name has one component. The
    -- modules of the exporter are taken from the library, whatever these
    -- directories contain.
    unless d.getRoot == `LcnfInterface || d.getRoot == `LcnfExport do
      let before := (known.zip records).take (found.getD known.length)
      for (dir, recorded) in before do
        if let some record ← recordOf? dir recorded d then
          loadedElsewhereError m d olean dir record
        let link := modToFilePath dir d "olean"
        if d.getPrefix.isAnonymous && (← isDanglingLink link) then
          throwError "module {m} imports the module {d}, which Lean found at \
            {olean.getD ""}, although {link} is a symbolic link to a file \
            that does not exist, in a directory that Lean searched first. If \
            the command has manifests, a manifest lists that file as the \
            .olean file of the module: compile the module first, or remove \
            the entry."
    if found.isSome then
      let unit := unitName d
      if let some d' := units[unit.toLower]? then
        if d' != d then sameUnitError d' d
      units := units.insert unit.toLower d
      loaded := loaded.push d
  writeModules (out.withExtension "lean-loaded") loaded

/-- Writes `UNIT.lean-loaded` in `dir` for the module `m`, which has been
exported into `dir`: the modules that Lean loaded for `m` and found in `dir`,
other than the exporter's own modules, which are compiled into `dir` too. The
driver compiles the user's modules into `dir`, and gives Lean no other
directory to search, so the user's modules that Lean loaded are among these.
The driver tells them from a module that Lean alone compiled into `dir`: it
has a record of each of them. As for `exportOnly`, Lean can have inlined all
the code of such a module that `m` uses, in which case the export names it
nowhere else. Fails if `dir` has an `.olean` file for a module that Lean
found elsewhere: the file that the driver would check would not be the one
that Lean read. Fails also if `dir` has the record of the unit of such a
module, without its `.olean` file (see `loadedElsewhereError`). The driver
removes the `.olean` file of a module when a compilation of the module
starts, so this is the state that a failed compilation leaves. -/
def writeLoaded (dir : System.FilePath) (m : Name) : ExportM Unit := do
  let env ← getEnv
  let records ← recordedUnits dir
  let mut loaded : Array Name := #[]
  for d in env.header.moduleNames do
    if d == m || d.getRoot == `LcnfInterface || d.getRoot == `LcnfExport then
      continue
    let inDir := modToFilePath dir d "olean"
    let olean ← try some <$> findOLean d catch _ => pure none
    if olean == some inDir then loaded := loaded.push d
    else if ← inDir.pathExists then
      throwError "module {m} imports the module {d}, which Lean found at \
        {olean.getD ""} although {inDir} exists: remove one of the two."
    else if let some record ← recordOf? dir records d then
      loadedElsewhereError m d olean dir record
  writeModules (dir / s!"{unitName m}.lean-loaded") loaded

end LcnfExport

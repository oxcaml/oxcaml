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

import Lean.Elab.Import

/-!
Prints the modules that Lean files import directly, as found by Lean's own
header parser. The output has one line per file, in the format of
`ocamldep -modules`: the file, a colon, then the imported modules in header
order, each listed once. For a file under Lean's module system, the modules
are preceded by -lean-module, the option with which such a file is compiled.
A space in the name of a file is preceded by a backslash, as in the output of
`ocamldep`.
The imported modules need not have been compiled. A file whose header does
not parse is an error, in which case nothing is printed.

Usage: lean --run LcnfDeps.lean FILE...
-/

open Lean

def main (files : List String) : IO UInt32 := do
  let mut lines := #[]
  for file in files do
    -- The parser that Lean uses when it elaborates a file. Lean's fast
    -- import parser would read the start of `import allowed` as `all`.
    let parsed ←
      try
        let inputCtx := Parser.mkInputContext (← IO.FS.readFile file) file
        let (header, _, messages) ← Parser.parseHeader inputCtx
        if messages.hasErrors then
          let texts ← messages.toList.mapM (·.toString)
          throw (IO.userError (String.join texts).trimAscii.toString)
        pure (Except.ok header)
      catch e => pure (Except.error e)
    let header ← match parsed with
      | .ok header => pure header
      | .error e =>
        IO.eprintln s!"Cannot read the header of the Lean file {file}, which \
          lists its imports: {e}"
        return 1
    let mut modules : Array Name := #[]
    for i in Elab.headerToImports header do
      unless modules.contains i.module do modules := modules.push i.module
    -- `-lean-module` marks a file under Lean's module system. A module of
    -- that name would be printed as `«-lean-module»`, because names are
    -- printed in Lean syntax, with components that are not identifiers
    -- quoted.
    let words :=
      (if Elab.HeaderSyntax.isModule header then ["-lean-module"] else [])
        ++ modules.toList.map toString
    let target := file.replace " " "\\ "
    lines := lines.push (String.join (s!"{target}:" :: words.map (s!" {·}")))
  for line in lines do IO.println line
  return 0

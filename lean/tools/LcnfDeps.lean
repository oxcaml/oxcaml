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

/-
The modules that Lean files import directly, as Lean's own parser of headers
finds them, printed for each file on one line in the form of
[ocamldep -modules]: the file, a colon, then the modules in the order of the
header, each once, preceded by the word module for a file under Lean's module
system. The imports need not be compiled. A file whose header does not parse
is an error, and then nothing is printed.

Usage: lean --run LcnfDeps.lean FILE...
-/
import Lean.Elab.ParseImportsFast
open Lean

def main (files : List String) : IO UInt32 := do
  let mut lines := #[]
  for file in files do
    let header ←
      try parseImports' (← IO.FS.readFile file) file
      catch e =>
        IO.eprintln s!"The header of the Lean file {file}, which says what it \
          imports, cannot be read: {e}"
        return 1
    let mut modules : Array Name := #[]
    for i in header.imports do
      unless modules.contains i.module do modules := modules.push i.module
    -- The keyword [module], which cannot be the name of a module, marks a
    -- file under Lean's module system.
    let words := (if header.isModule then ["module"] else [])
      ++ modules.toList.map toString
    lines := lines.push (String.join (s!"{file}:" :: words.map (s!" {·}")))
  for line in lines do IO.println line
  return 0

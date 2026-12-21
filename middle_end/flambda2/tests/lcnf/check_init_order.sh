#!/usr/bin/env bash

# OxCaml
# Jane Street
#
# MIT License
#
# Copyright (c) 2026 Jane Street Group LLC
# opensource-contacts@janestreet.com
#
# Permission is hereby granted, free of charge, to any person obtaining a
# copy of this software and associated documentation files (the "Software"),
# to deal in the Software without restriction, including without limitation
# the rights to use, copy, modify, merge, publish, distribute, sublicense,
# and/or sell copies of the Software, and to permit persons to whom the
# Software is furnished to do so, subject to the following conditions:
#
# The above copyright notice and this permission notice shall be included
# in all copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
# THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
# FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
# DEALINGS IN THE SOFTWARE.

# Compares the order in which the exporter puts the initialisers of each
# module of Lean's libraries with the order in which a program built by Lean
# runs them. Lean does not store that order, and the exporter derives it
# from what Lean stores (see lean/tools/LcnfExport/InitOrder.lean). The
# reference is the C code that Lean generated for the module, in which the
# initialisation function of the module calls the initialisers in order.
#
# The C code is that of a build of Lean from source, in
# LEAN_BUILD_DIR/lib/temp (for example build/release/stage1 of a checkout of
# Lean). LEAN must be the Lean of that build. The check is therefore not one
# of those that run for every change. Run it when the version of Lean
# changes, and revise the table of
# lean/tools/LcnfExport/InitOrderExceptions.lean from what it reports:
#
#   REJECTED MODULE: MESSAGE   the exporter rejects the module. If the
#       cause is a pair of initialisers that only their positions order,
#       check the module by adding it to the table, and keep the entry if
#       the check then passes.
#   ORDER MODULE: ...          the order of the exporter is not that of the
#       C code. An entry of the table for the module is wrong.
#   NO C CODE MODULE           the build has no C file for the module.
#
# The modules are those that Init, Std and Lean import. Finding fewer than
# 300 modules with initialisers (there are about 650) is reported too. The
# exit status is 0 if there is nothing to report.
#
# Usage: check_init_order.sh LEAN_BUILD_DIR WORK_DIR
#
# Environment: OCAMLOPT and LEAN, as for run.sh.

set -eu -o pipefail

if [ $# -ne 2 ]; then
  echo "usage: $0 LEAN_BUILD_DIR WORK_DIR" >&2
  exit 2
fi
build=$(cd "$1" && pwd)
work=$2
here=$(cd "$(dirname "$0")" && pwd)
. "$here/common.sh"
read_settings || exit 2

mkdir -p "$work/init_order/LcnfExport"
cd "$work/init_order"
export=$("${ocamlopt[@]}" -where)/lean_export

# The modules of the exporter that give the order, each after those that it
# imports.
for module in Sexp KnownValues Basic InitOrderExceptions InitOrder; do
  (cd "$export" &&
    LEAN_PATH=$OLDPWD "$lean" -o "$OLDPWD/LcnfExport/$module.olean" \
      "LcnfExport/$module.lean")
done

cat > Initordercheck.lean <<'END'
import Lean
import LcnfExport.InitOrder
open Lean

/-- For each initialisation function of the C code of a module, the
functions that it calls without arguments, in order. -/
def initCalls (text : String) : Array (Array String) := Id.run do
  let mut functions := #[]
  let mut current : Option (Array String) := none
  for line in text.splitOn "\n" do
    if line.startsWith "LEAN_EXPORT lean_object* "
        && line.endsWith "(uint8_t builtin) {" then
      current := some #[]
    else if line.startsWith "}" then
      if let some calls := current then functions := functions.push calls
      current := none
    else if let some calls := current then
      if line.startsWith "res = " && line.endsWith "();" then
        let name := (line.splitOn "res = ")[1]!.splitOn "();" |>.head!
        current := some (calls.push name)
  return functions

def main (args : List String) : IO UInt32 := do
  let [build] := args | return 2
  initSearchPath (← findSysroot)
  let env ← importModules
    #[{ module := `Init }, { module := `Std }, { module := `Lean }] {}
  let context : Core.Context :=
    { fileName := "<init-order>", fileMap := default, maxHeartbeats := 0 }
  let mut withInitialisers := 0
  let mut problems := 0
  let names := env.header.moduleNames
  for modName in names, modIdx in [0:names.size] do
    let order? ← (LcnfExport.initialisers modIdx |>.run' context
      { env }).toBaseIO
    match order? with
    | .error e =>
      problems := problems + 1
      IO.println s!"REJECTED {modName}: {← e.toMessageData.toString}"
    | .ok order =>
      if order.isEmpty then continue
      withInitialisers := withInitialisers + 1
      -- The C function that runs an initialiser: the action, or the
      -- function that computes the constant.
      let expected := order.map fun (n, isAction) =>
        let function :=
          if isAction then n else (getInitFnNameFor? env n).getD n
        function.mangle "l_"
      let file := modName.components.foldl (init := build ++ "/lib/temp")
        fun path component => s!"{path}/{component}"
      let text? ← (IO.FS.readFile s!"{file}.c").toBaseIO
      let .ok text := text?
        | problems := problems + 1
          IO.println s!"NO C CODE {modName}"
      for calls in initCalls text do
        let calls := calls.filter expected.contains
        if calls != expected.filter calls.contains then
          problems := problems + 1
          IO.println s!"ORDER {modName}: Lean runs {calls}; the exporter \
            gives {expected.filter calls.contains}"
  IO.println s!"{withInitialisers} modules with initialisers, {problems} \
    problems"
  if withInitialisers < 300 then
    IO.println "expected at least 300 modules with initialisers"
    return 1
  return if problems == 0 then 0 else 1
END
LEAN_PATH=$PWD "$lean" --run Initordercheck.lean "$build"

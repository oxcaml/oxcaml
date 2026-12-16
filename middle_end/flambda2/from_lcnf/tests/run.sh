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

# Compiles each Lean test module with OxCaml and compares what it computes
# with what Lean itself computes.
#
# Each test is a Lean module defining either [results : List String], whose
# elements are printed, or [main : IO Unit], whose standard output is
# compared. A main-style test reads its standard input from NAME.stdin in
# this directory if there is one (and from /dev/null otherwise), and runs in
# WORK_DIR, so it may use relative paths there. A test may import other
# modules of this directory.
#
# Usage: run.sh WORK_DIR [TEST...]
# (TEST is a module name such as Data, defaulting to all of them)
#
# Environment:
#   OCAMLOPT   the compiler, with any options it needs to find the unix and
#              lean_runtime libraries and the exporter (default: ocamlopt
#              -I +unix -I +lean_runtime, for an installed compiler)
#   LEAN       the Lean executable (default: lean)
#   LEAN_TEST_LIBS  the libraries to link with before those made from Lean
#              (default: unix.cmxa lean_runtime.cmxa)
#   LEAN_TEST_TIMEOUT  seconds allowed to each test program (default: 300)
#
# WORK_DIR keeps what is compiled from Lean's libraries (in WORK_DIR/_lean)
# between runs; use a new one after changing the compiler or the exporter.

set -eu -o pipefail

if [ $# -lt 1 ]; then
  echo "usage: $0 WORK_DIR [TEST...]" >&2
  exit 2
fi
work=$1
shift
here=$(cd "$(dirname "$0")" && pwd)
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
lean=${LEAN:-lean}
libs=${LEAN_TEST_LIBS:-unix.cmxa lean_runtime.cmxa}
timeout=${LEAN_TEST_TIMEOUT:-300}
flags="-O3 -dflambda-invariants -flambda2-kind-checks -I _lean -lean $lean"

if [ $# -eq 0 ]; then
  # Every module that defines [results] or [main] is a test.
  set -- $(cd "$here" && grep -l -e '^def results ' -e '^def main ' *.lean \
    | sed 's/\.lean$//')
fi

mkdir -p "$work"
cd "$work"
cp "$here"/*.lean .

limited() {
  perl -e 'alarm shift; exec @ARGV or exit 127' "$timeout" "$@"
}

# The modules of this directory that a module imports.
imports() {
  for module in $(sed -n 's/^import \([A-Za-z0-9_]*\)$/\1/p' "$1.lean"); do
    if [ -f "$here/$module.lean" ]; then echo "$module"; fi
  done
}

# Compiles a module after those it imports, once per run, and adds their
# object files, in link order, to [objects].
compiled=" "
compile() {
  local module
  case $compiled in *" $1 "*) return 0 ;; esac
  for module in $(imports "$1"); do
    compile "$module" || return 1
  done
  if ! $ocamlopt $flags -c "$1.lean" > "$1.compile.log" 2>&1; then
    echo "  $1.lean does not compile; see $work/$1.compile.log"
    return 1
  fi
  compiled="$compiled$1 "
}

objects() {
  local module
  for module in $(imports "$1"); do objects "$module"; done
  echo "$1.cmx"
}

# The first occurrence of each word.
unique() {
  awk '{ for (i = 1; i <= NF; i++) if (!seen[$i]++) printf "%s ", $i }'
}

run_test() {
  local test=$1 input=/dev/null program
  if [ -f "$here/$test.stdin" ]; then input=$here/$test.stdin; fi
  compile "$test" || return 1
  if grep -q '^def results ' "$test.lean"; then
    cat > "Run$test.lean" <<END
import $test
def main : IO Unit := do
  for line in results do IO.println line
END
    cat > "${test}_main.ml" <<END
let () = Lean_types.Program.start ()
let () = List.iter print_endline $test.results
END
    program="Run$test.lean"
  else
    cat > "${test}_main.ml" <<END
let () =
  Lean_types.Program.start ();
  match $test.main () with
  | Ok () -> ()
  | Error _ -> prerr_endline "main failed"; exit 1
END
    program="$test.lean"
  fi
  if ! LEAN_PATH=_lean limited "$lean" --run "$program" < "$input" \
      > "$test.expected" 2> "$test.lean.stderr"; then
    echo "  Lean fails on $program; see $work/$test.lean.stderr"
    return 1
  fi
  if ! $ocamlopt $flags -o "$test.exe" $libs _lean/lean_lib.cmxa \
      $(objects "$test" | tr '\n' ' ' | unique) "${test}_main.ml" \
      > "$test.link.log" 2>&1; then
    echo "  $test does not link; see $work/$test.link.log"
    return 1
  fi
  if ! limited "./$test.exe" < "$input" > "$test.actual" \
      2> "$test.stderr"; then
    echo "  $test.exe fails; see $work/$test.stderr"
    return 1
  fi
  if ! diff "$test.expected" "$test.actual" > "$test.diff"; then
    echo "  $test prints something else than Lean; see $work/$test.diff"
    return 1
  fi
}

failed=0
for test in "$@"; do
  if run_test "$test"; then
    echo "PASS $test"
  else
    echo "FAIL $test"
    failed=1
  fi
done
exit $failed

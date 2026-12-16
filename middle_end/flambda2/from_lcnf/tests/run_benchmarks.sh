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

# Compiles the benchmark programs of Lean's own repository
# (tests/compile_bench) with OxCaml, runs each with the arguments that
# Lean's test suite gives it, and compares its output with the expected
# output kept beside it. A program without expected output only has to run.
#
# Usage: run_benchmarks.sh LEAN_SOURCES WORK_DIR [BENCHMARK...]
# (LEAN_SOURCES is a checkout of Lean's repository at the version of the
# toolchain; BENCHMARK is a file name of tests/compile_bench without
# [.lean], defaulting to all those that can work)
#
# Environment: OCAMLOPT, LEAN, LEAN_TEST_LIBS and LEAN_TEST_TIMEOUT, as for
# run.sh.

set -eu -o pipefail

if [ $# -lt 2 ]; then
  echo "usage: $0 LEAN_SOURCES WORK_DIR [BENCHMARK...]" >&2
  exit 2
fi
sources=$(cd "$1/tests/compile_bench" && pwd)
work=$2
shift 2
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
lean=${LEAN:-lean}
libs=${LEAN_TEST_LIBS:-unix.cmxa lean_runtime.cmxa}
timeout=${LEAN_TEST_TIMEOUT:-300}
flags="-O3 -I _lean -lean $lean"

# These need parts of Lean that the runtime does not have: the elaborator,
# the kernel, the language server, or the whole Lean library initialised.
skipped=" identifier_completion ilean_roundtrip incr_header_load \
incr_header_save parser server_startup watchdogRss \
workspaceSymbolsNewRanges "

if [ $# -eq 0 ]; then
  for file in "$sources"/*.lean; do
    name=$(basename "$file" .lean)
    case $skipped in *" $name "*) ;; *) set -- "$@" "$name" ;; esac
  done
fi

mkdir -p "$work"
cd "$work"

# Lean's programs recurse deeply, and Lean runs them on a large stack.
ulimit -s "$(ulimit -H -s)" 2> /dev/null || true
OCAMLRUNPARAM=${OCAMLRUNPARAM:-Xmain_stack_size=2000000000}
export OCAMLRUNPARAM

limited() {
  perl -e 'alarm shift; exec @ARGV or exit 127' "$timeout" "$@"
}

# The arguments that Lean's test suite passes: the first TEST_ARGS of the
# [.init.sh] file of the benchmark.
arguments() {
  if [ -f "$sources/$1.lean.init.sh" ]; then
    sed -n 's/^TEST_ARGS=( *\(.*[^ ]\) *)$/\1/p' "$sources/$1.lean.init.sh" \
      | head -n 1
  fi
}

run_benchmark() {
  local name=$1 module args type call ok file
  module=Bench_$(echo "$name" | tr '.-' '__')
  cp "$sources/$name.lean" "$module.lean" || return 1
  # Data files that the program reads.
  for file in "$sources/$name"[!.]* "$sources/$name.lean".*; do
    case $file in
      *.init.sh | *.out.expected | *.lean) ;;
      *) if [ -f "$file" ]; then cp "$file" . || return 1; fi ;;
    esac
  done
  if ! $ocamlopt $flags -c "$module.lean" > "$module.compile.log" 2>&1; then
    echo "  $name does not compile; see $work/$module.compile.log"
    return 1
  fi
  args=$(arguments "$name")
  type=$(awk '/^val main/ { on = 1 } on { print } on && /^$/ { exit }' \
    "_lean/$module.mli" | tr '\n' ' ')
  case $type in
    *"string list"*)
      call="$module.main [$(for a in $args; do printf '"%s"; ' "$a"; done)] ()"
      ;;
    *) call="$module.main ()" ;;
  esac
  case $type in
    *"(int32,"* | *"(int,"*) ok="Ok code -> exit (Obj.magic code : int)" ;;
    *) ok="Ok _ -> ()" ;;
  esac
  cat > "${module}_main.ml" <<END
let () =
  Lean_types.Program.start ();
  match $call with
  | $ok
  | Error _ -> prerr_endline "main failed"; exit 1
END
  if ! $ocamlopt $flags -o "$module.exe" $libs _lean/lean_lib.cmxa \
      "$module.cmx" "${module}_main.ml" > "$module.link.log" 2>&1; then
    echo "  $name does not link; see $work/$module.link.log"
    return 1
  fi
  if ! limited "./$module.exe" < /dev/null > "$module.out" \
      2> "$module.err"; then
    echo "  $name fails; see $work/$module.err"
    return 1
  fi
  if [ -f "$sources/$name.lean.out.expected" ]; then
    # Timings vary.
    sed 's/^\(measurement: [^ ]*\) .*/\1 .../' "$module.out" \
      > "$module.out.normalised"
    if ! diff "$sources/$name.lean.out.expected" "$module.out.normalised" \
        > "$module.diff"; then
      echo "  $name prints something unexpected; see $work/$module.diff"
      return 1
    fi
  fi
}

failed=0
for name in "$@"; do
  start=$(date +%s)
  if run_benchmark "$name"; then
    echo "PASS $name ($(($(date +%s) - start))s)"
  else
    echo "FAIL $name"
    failed=1
  fi
done
exit $failed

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
# Lean's test suite passes to it, and checks it as Lean's test suite does.
# Its standard output and error together must match the expected output
# stored beside it, or be empty if there is none, and it must exit with
# status 0. A program that Lean's test suite does not run (one with a
# [.no_test] file) need only exit with status 0, and is reported as RAN
# instead of PASS.
#
# Usage: run_benchmarks.sh LEAN_SOURCES WORK_DIR [BENCHMARK...]
# (LEAN_SOURCES is a checkout of Lean's repository at the version of the
# toolchain. BENCHMARK is the name of a file in tests/compile_bench without
# [.lean]. The default is every benchmark that can work with OxCaml.)
#
# Environment: OCAMLOPT, LEAN, LEAN_TEST_LIBS and LEAN_TEST_TIMEOUT, as for
# run.sh. OCAMLRUNPARAM is passed to the programs (default:
# Xmain_stack_size=2000000000).

set -eu -o pipefail

if [ $# -lt 2 ]; then
  echo "usage: $0 LEAN_SOURCES WORK_DIR [BENCHMARK...]" >&2
  exit 2
fi
here=$(cd "$(dirname "$0")" && pwd)
. "$here/common.sh"
sources=$(cd "$1/tests/compile_bench" && pwd)
work=$2
shift 2
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
lean=${LEAN:-lean}
libs=${LEAN_TEST_LIBS:-}
timeout=${LEAN_TEST_TIMEOUT:-300}
positive_integer LEAN_TEST_TIMEOUT "$timeout" || exit 2
flags="-O3 -I _lean -lean $lean"

# These need parts of Lean that the runtime lacks: the elaborator, the
# kernel, the language server, or the initialisation of the whole Lean
# library.
skipped=" identifier_completion ilean_roundtrip incr_header_load \
incr_header_save parser server_startup watchdogRss \
workspaceSymbolsNewRanges "

if [ $# -eq 0 ]; then
  for file in "$sources"/*.lean; do
    name=$(basename "$file" .lean)
    case $skipped in *" $name "*) ;; *) set -- "$@" "$name" ;; esac
  done
  if [ $# -eq 0 ]; then
    echo "no benchmark program in $sources" >&2
    exit 2
  fi
fi

mkdir -p "$work"
cd "$work"

# Lean's programs recurse deeply, and Lean runs them on a large stack.
ulimit -s "$(ulimit -H -s)" 2> /dev/null || true
OCAMLRUNPARAM=${OCAMLRUNPARAM:-Xmain_stack_size=2000000000}
export OCAMLRUNPARAM

# The arguments that Lean's test suite passes: the first TEST_ARGS of the
# [.init.sh] file of the benchmark.
arguments() {
  if [ -f "$sources/$1.lean.init.sh" ]; then
    sed -n '/^TEST_ARGS=( *\(.*[^ ]\) *)$/{s//\1/p;q;}' \
      "$sources/$1.lean.init.sh"
  fi
}

run_benchmark() {
  local name=$1 module file status=0 ending
  module=Bench_$(echo "$name" | tr '.-' '__')
  cp "$sources/$name.lean" "$module.lean" || return 1
  # Data files that the program reads.
  for file in "$sources/$name"[!.]* "$sources/$name.lean".*; do
    case $file in
      *.init.sh | *.out.expected | *.lean) ;;
      *) if [ -f "$file" ]; then cp "$file" . || return 1; fi ;;
    esac
  done
  $ocamlopt $flags -c "$module.lean" > "$module.compile.log" 2>&1 \
    || status=$?
  if [ "$status" != 0 ]; then
    echo "  $name (compile): ocamlopt -c $module.lean exited $status," \
      "expected 0; see $work/$module.compile.log"
    return 1
  fi
  $ocamlopt $flags -o "$module.exe" $libs "$module.cmx" \
    > "$module.link.log" 2>&1 || status=$?
  if [ "$status" != 0 ]; then
    echo "  $name (link): ocamlopt -o $module.exe exited $status," \
      "expected 0; see $work/$module.link.log"
    return 1
  fi
  # As in run.sh, the files of an earlier run are removed first, and each
  # step that must succeed is followed by [|| return 1].
  rm -f "$module.ending" "$module.out" "$module.out.normalised" \
    "$module.diff" || return 1
  run_limited "$timeout" "$module.ending" "./$module.exe" \
    $(arguments "$name") < /dev/null > "$module.out" 2>&1 || return 1
  ending=$(cat "$module.ending") || return 1
  if [ "$ending" != "exit 0" ]; then
    echo "  $name (run): ./$module.exe $(describe_ending "$timeout" \
      "$ending"), expected exit 0; see $work/$module.out"
    return 1
  fi
  if [ -f "$sources/$name.lean.no_test" ]; then
    return 0
  fi
  # Timings vary.
  sed 's/^\(measurement: [^ ]*\) .*/\1 .../' "$module.out" \
    > "$module.out.normalised" || return 1
  if [ -f "$sources/$name.lean.out.expected" ]; then
    if ! diff "$sources/$name.lean.out.expected" "$module.out.normalised" \
        > "$module.diff"; then
      echo "  $name (run): standard output and error differ from" \
        "$name.lean.out.expected; see $work/$module.diff"
      return 1
    fi
  elif [ -s "$module.out" ]; then
    echo "  $name (run): prints something, and there is no" \
      "$name.lean.out.expected; see $work/$module.out"
    return 1
  fi
}

failed=0
for name in "$@"; do
  start=$(date +%s)
  if run_benchmark "$name"; then
    if [ -f "$sources/$name.lean.no_test" ]; then
      echo "RAN $name ($(($(date +%s) - start))s; Lean's test suite does" \
        "not check its output)"
    else
      echo "PASS $name ($(($(date +%s) - start))s)"
    fi
  else
    echo "FAIL $name"
    failed=1
  fi
done
exit $failed

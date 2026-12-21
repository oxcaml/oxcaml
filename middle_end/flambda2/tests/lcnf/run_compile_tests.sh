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

# Compiles the programs of the compile suite of Lean's own repository
# (tests/compile) with OxCaml, and runs each one as Lean's test suite does.
# A program runs with the arguments, environment and stack limit set by its
# [.init.sh] file (by default no arguments and a stack limit of 8192 KB).
# Its standard output and error are compared with the [.out.expected] file
# beside it, and must be empty if there is no such file. Its exit status is
# compared with TEST_EXIT, which is 0 by default. A TEST_EXIT of
# "nonzero" requires an exit with a status from 1 to 255, or SIGABRT for the
# programs that Lean aborts. Lean also runs each program in its
# interpreter, which this script does not do.
#
# The programs are compiled in WORK_DIR/compile_tests, and run in a copy of
# tests/compile below it, since some of them read the files there. As in
# run.sh, the code compiled from Lean's libraries is kept in WORK_DIR/_lean.
#
# Usage: run_compile_tests.sh LEAN_SOURCES WORK_DIR [TEST...]
# (LEAN_SOURCES is a checkout of Lean's repository at the version of the
# toolchain. TEST is the name of a file in tests/compile without [.lean].
# The default is every program.)
#
# Five lists beside this script, with one program per line, record the
# programs that are not expected to behave as under Lean, or that are not
# run each time:
#   compile_tests.skip            programs that cannot work with OxCaml,
#                                 with the reason. They are not run unless
#                                 named on the command line.
#   compile_tests.import_all      programs that import all of Lean or of
#                                 Lake. They are not run unless
#                                 LEAN_TEST_IMPORT_ALL is set and not empty,
#                                 or they are named on the command line.
#   compile_tests.known_failures  programs that fail because of a defect in
#                                 the compiler or the runtime, with a
#                                 diagnosis. They are run, and any that
#                                 passes is reported.
#   compile_tests.normalise       programs whose output cannot be entirely
#                                 the same under OxCaml, with a Perl
#                                 substitution applied to each line of the
#                                 output and of the expected output.
#   compile_tests.slow            programs that are much slower with OxCaml,
#                                 with the number by which their time limit
#                                 is multiplied, and the reason.
#
# The exit status is 0 if every program behaves as expected.
#
# Environment: OCAMLOPT, LEAN, LEAN_TEST_LIBS, LEAN_TEST_TIMEOUT and
# LEAN_TEST_IMPORT_ALL, as for run.sh.

set -eu -o pipefail

if [ $# -lt 2 ]; then
  echo "usage: $0 LEAN_SOURCES WORK_DIR [TEST...]" >&2
  exit 2
fi
here=$(cd "$(dirname "$0")" && pwd)
. "$here/common.sh"
sources=$(cd "$1/tests/compile" && pwd)
work=$2
shift 2
read_settings || exit 2
flags=(-O3 -dflambda-invariants -flambda2-kind-checks -I ../_lean
  -lean-dir ../_lean -lean "$lean")

explicit=
if [ $# -eq 0 ]; then
  for file in "$sources"/*.lean; do
    if [ -f "$file" ]; then set -- "$@" "$(basename "$file" .lean)"; fi
  done
  if [ $# -eq 0 ]; then
    echo "no test program in $sources" >&2
    exit 2
  fi
else
  explicit=1
fi

mkdir -p "$work/compile_tests/pile"
cd "$work/compile_tests"
work=$PWD
for file in "$sources"/*; do
  if [ -f "$file" ]; then cp "$file" pile; fi
done

# The programs that Lean aborts (SIGABRT) when their stack overflows, as
# the OxCaml runtime also does.
aborting=" StackOverflow StackOverflowTask "

# Some programs run Lean, which Lean's test suite puts on the path.
if command -v "$lean" > /dev/null; then
  PATH=$(dirname "$(command -v "$lean")"):$PATH
  export PATH
fi

# Prints the reason given for a program in a list, if the program is listed.
listed() {
  awk -v name="$2" '$1 == name { $1 = ""; sub(/^ */, ""); print; exit }' \
    "$here/$1"
}

# Succeeds if Lean's marker files show that Lean only interprets the program.
not_compiled() {
  if [ -f "$sources/$1.lean.do_compile_test" ]; then return 1; fi
  if [ -f "$sources/$1.lean.no_compile_test" ]; then return 0; fi
  if [ -f "$sources/$1.lean.do_compile" ]; then return 1; fi
  [ -f "$sources/$1.lean.no_compile" ]
}

# Runs the program as Lean's run_test.sh does, in a subshell, since the
# [.init.sh] file changes the environment.
execute() (
  TEST_ARGS=()
  TEST_EXIT=0
  if [ -f "$sources/$1.lean.init.sh" ]; then
    # shellcheck source=/dev/null
    . "$sources/$1.lean.init.sh"
  fi
  ulimit -S -s "${TEST_STACK_SIZE:-8192}"
  cd pile || exit 1
  run_limited "$timeout" "../$2.ending" ../compile_test.exe \
    ${TEST_ARGS[@]+"${TEST_ARGS[@]}"} < /dev/null > "../$2.out" 2>&1 \
    || exit 1
  echo "$TEST_EXIT" > "../$2.status.expected" || exit 1
)

run_test() {
  local name=$1 module ending expected rule slow status=0
  # The time limit of this program, which [execute] also uses.
  local timeout=$timeout
  slow=$(listed compile_tests.slow "$name") || return 1
  if [ -n "$slow" ]; then timeout=$((timeout * ${slow%% *})); fi
  module=Compile_$(echo "$name" | tr '.-' '__')
  cp "$sources/$name.lean" "$module.lean" || return 1
  logged "$name (compile): ocamlopt -c $module.lean" \
    "$work/$module.compile.log" "${ocamlopt[@]}" "${flags[@]}" \
    -c "$module.lean" || return 1
  # Every program is linked to the same file, so that only one executable is
  # kept.
  rm -f compile_test.exe
  logged "$name (link): ocamlopt -o compile_test.exe" "$work/$module.link.log" \
    "${ocamlopt[@]}" "${flags[@]}" -o compile_test.exe ${libs[@]+"${libs[@]}"} \
    "$module.cmx" || return 1
  if [ -f "$sources/$name.lean.before.sh" ]; then
    (cd pile && bash -- "$name.lean.before.sh") || status=$?
    if [ "$status" != 0 ]; then
      echo "  $name (before): $name.lean.before.sh exited $status," \
        "expected 0"
      return 1
    fi
  fi
  # As in run.sh, the files of an earlier run are removed first, and each
  # step that must succeed is followed by [|| return 1] (or [|| exit 1] in
  # [execute]).
  rm -f "$module.ending" "$module.out" "$module.status.expected" \
    "$module.out.expected" "$module.diff" || return 1
  execute "$name" "$module" || return 1
  ending=$(cat "$module.ending") || return 1
  expected=$(cat "$module.status.expected") || return 1
  # Timings vary.
  perl -p -i -e \
    's/^measurement: (\S+) \S+( \S+)?$/measurement: $1 .../' "$module.out" \
    || return 1
  rule=$(listed compile_tests.normalise "$name") || return 1
  if [ -f "$sources/$name.lean.out.ignored" ]; then
    :
  elif [ -f "$sources/$name.lean.out.expected" ]; then
    perl -p -e "$rule" "$sources/$name.lean.out.expected" \
      > "$module.out.expected" || return 1
    perl -p -i -e "$rule" "$module.out" || return 1
    if ! diff --strip-trailing-cr "$module.out.expected" "$module.out" \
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
  case $expected in
    nonzero)
      expected="an exit with a status from 1 to 255"
      case $aborting in *" $name "*) expected="$expected, or signal 6" ;; esac
      case $ending in
        "exit 0") ;;
        "exit "*) expected=$ending ;;
        "signal 6")
          case $aborting in *" $name "*) expected=$ending ;; esac ;;
      esac ;;
    *) expected="exit $expected" ;;
  esac
  if [ "$ending" != "$expected" ]; then
    echo "  $name (run): compile_test.exe $(describe_ending "$timeout" \
      "$ending"), expected $expected; see $work/$module.out"
    return 1
  fi
  if [ -f "$sources/$name.lean.after.sh" ]; then
    (cd pile && bash -- "$name.lean.after.sh") || status=$?
    if [ "$status" != 0 ]; then
      echo "  $name (after): $name.lean.after.sh exited $status," \
        "expected 0"
      return 1
    fi
  fi
}

passed=0 skipped=0 known=0 failed=0 fixed=0
for name in "$@"; do
  reason=$(listed compile_tests.skip "$name")
  if [ -z "$reason" ] && [ -z "${LEAN_TEST_IMPORT_ALL:-}" ]; then
    reason=$(listed compile_tests.import_all "$name")
  fi
  if [ -z "$explicit" ] && not_compiled "$name"; then
    reason=${reason:-Lean only interprets it}
  elif [ -n "$explicit" ]; then
    reason=
  fi
  if [ -n "$reason" ]; then
    echo "SKIP $name: $reason"
    skipped=$((skipped + 1))
    continue
  fi
  diagnosis=$(listed compile_tests.known_failures "$name")
  start=$(date +%s)
  if run_test "$name"; then
    if [ -n "$diagnosis" ]; then
      echo "UNEXPECTED PASS $name (known failure: $diagnosis)"
      fixed=$((fixed + 1))
    else
      echo "PASS $name ($(($(date +%s) - start))s)"
      passed=$((passed + 1))
    fi
  elif [ -n "$diagnosis" ]; then
    echo "KNOWN FAILURE $name: $diagnosis"
    known=$((known + 1))
  else
    echo "FAIL $name"
    failed=$((failed + 1))
  fi
done
echo "$passed passed, $skipped skipped, $known known failures," \
  "$failed failed, $fixed passed that are listed as known failures"
[ "$failed" -eq 0 ] && [ "$fixed" -eq 0 ]

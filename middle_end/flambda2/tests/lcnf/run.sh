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

# Compiles each Lean test module with OxCaml and compares its results with
# those of the program that Lean's native backend builds from the same
# module (lean -c, then leanc).
#
# Each test is a Lean module that defines either [results : List String],
# whose elements are printed, or [main], whose standard output and exit
# status are compared. A test reads its standard input from NAME.stdin in
# this directory if that file exists, and from /dev/null otherwise. It
# receives the arguments listed in NAME.args, one per line, if that file
# exists. It runs in WORK_DIR, so it may use relative paths there.
#
# The standard error of a test must match that of Lean. Both are normalised
# by normalise_stderr, in common.sh, before the comparison.
#
# A test of a difference from Lean that LEAN-SEMANTIC-DIFFERENCES.md
# describes has a file NAME.stdout.expected or NAME.stderr.expected. The
# output of the OxCaml program on that stream is compared with the contents
# of the file, and not with the output of Lean. A difference that only exists
# on one system has a file with the name of the system, as uname -s prints it,
# such as NAME.stdout.expected-Darwin, which takes precedence there.
#
# A test fails if its program times out, is killed by a signal or cannot be
# started, whether built by Lean or by OxCaml. A test may import other
# modules of this directory. A test that cannot run with the Lean in use is
# reported as skipped, with the reason.
#
# Usage: run.sh WORK_DIR [TEST...]
# (TEST is a module name such as Data. The default is every test module.)
#
# Environment:
#   OCAMLOPT   the compiler, with any options that it needs to find the unix
#              and lean_runtime libraries and the exporter (default: ocamlopt
#              -I +unix -I +lean_runtime, for an installed compiler)
#   LEAN       the Lean executable (default: lean)
#   LEANC      the command of Lean's toolchain that compiles and links the C
#              code that Lean generates (default: bin/leanc below the
#              directory that LEAN --print-prefix names)
#   LEAN_TEST_FLAGS  the options that select how OxCaml optimises the test
#              modules and the units of Lean's libraries (default: -O3)
#   LEAN_TEST_LIBS  libraries to link, placed before the object files of the
#              test (default: none; the driver adds the libraries that Lean
#              code needs)
#   LEAN_TEST_TIMEOUT  time limit in seconds for each run of a test program
#              (default: 300)
#   LEAN_TEST_IMPORT_ALL  if set and not empty, the test Importall runs too.
#              It imports all of Lean, so its first build in WORK_DIR
#              compiles about 1,570 modules of Lean's library, which takes
#              about an hour and 18 GB of memory. It is skipped otherwise.
#
# The code compiled from Lean's libraries is kept in WORK_DIR/_lean between
# runs. Use a new WORK_DIR after changing the compiler, the exporter or
# LEAN_TEST_FLAGS. The files of Lean's native backend are kept in
# WORK_DIR/native.

set -eu -o pipefail

if [ $# -lt 1 ]; then
  echo "usage: $0 WORK_DIR [TEST...]" >&2
  exit 2
fi
work=$1
shift
here=$(cd "$(dirname "$0")" && pwd)
. "$here/common.sh"
read_settings || exit 2
leanc=${LEANC:-$("$lean" --print-prefix)/bin/leanc}
# As in read_settings, the options may be on several lines.
read -r -d '' -a flags <<< "${LEAN_TEST_FLAGS--O3}" || true
flags+=(-dflambda-invariants -flambda2-kind-checks -I _lean -lean "$lean")

if [ $# -eq 0 ]; then
  modules=$(test_modules) || exit 2
  read -r -a modules <<< "${modules//$'\n'/ }"
  set -- "${modules[@]}"
fi

mkdir -p "$work/native"
cd "$work"
work=$PWD
cp "$here"/*.lean .

# The modules of this directory that a module imports.
imports() {
  for module in $(sed -n 's/^import \([A-Za-z0-9_]*\)$/\1/p' "$1.lean"); do
    if [ -f "$here/$module.lean" ]; then echo "$module"; fi
  done
}

# Compiles a module, after the modules that it imports, at most once per
# run. [objects] lists the object files of all of them in link order.
compiled=" "
compile() {
  local module
  case $compiled in *" $1 "*) return 0 ;; esac
  for module in $(imports "$1"); do
    compile "$module" || return 1
  done
  logged "$1 (compile): ocamlopt -c $1.lean" "$work/$1.compile.log" \
    "${ocamlopt[@]}" "${flags[@]}" -c "$1.lean" || return 1
  compiled="$compiled$1 "
}

objects() {
  local module
  for module in $(imports "$1"); do objects "$module"; done
  echo "$1.cmx"
}

# Translates a module to C with Lean, after the modules that it imports, at
# most once per run. [c_files] lists the C files of all of them.
translated=" "
translate() {
  local module
  case $translated in *" $1 "*) return 0 ;; esac
  for module in $(imports "$1"); do
    translate "$module" || return 1
  done
  logged "$1 (Lean): lean -c $1.lean" "$work/$1.lean.log" \
    env LEAN_PATH=native "$lean" -o "native/$1.olean" -c "native/$1.c" \
    "$1.lean" || return 1
  translated="$translated$1 "
}

c_files() {
  local module
  for module in $(imports "$1"); do c_files "$module"; done
  echo "native/$1.c"
}

# Removes repeated words, keeping the first occurrence of each.
unique() {
  awk '{ for (i = 1; i <= NF; i++) if (!seen[$i]++) printf "%s ", $i }'
}

run_test() {
  local test=$1 input args program expected actual client=() files
  local own_stdout own_stderr leans="Lean's"
  own_stdout=$(expected_file "$test" stdout) || return 1
  own_stderr=$(expected_file "$test" stderr) || return 1
  test_inputs "$test"
  compile "$test" || return 1
  if grep -q '^def results ' "$test.lean"; then
    cat > "Run$test.lean" <<END || return 1
import $test
def main : IO Unit := do
  for line in results do IO.println line
END
    cat > "${test}_main.ml" <<END || return 1
let () = Lean_program.start ()
let () = List.iter print_endline $test.results
END
    program="Run$test"
    client=("${test}_main.ml")
  else
    # The driver generates the entry point when the last unit of a program
    # is a Lean module that defines [main].
    program="$test"
  fi
  translate "$program" || return 1
  read -r -a files <<< "$(c_files "$program" | unique)" || return 1
  logged "$test (Lean): leanc -o $test.native" "$work/$test.leanc.log" \
    "$leanc" -O3 -o "$test.native" "${files[@]}" || return 1
  # The files of an earlier run are removed first, so that they cannot be
  # mistaken for the output of this run. This function runs as the condition
  # of an [if], where [set -e] has no effect, so every step that must succeed
  # is followed by [|| return 1].
  rm -f "$test.expected.status" "$test.lean.ending" "$test.expected" \
    "$test.lean.stdout" "$test.lean.stderr" "$test.ending" "$test.actual" \
    "$test.stderr" "$test.diff" "$test.stderr.wanted" \
    "$test.stderr.normalised" "$test.stderr.diff" || return 1
  run_limited "$timeout" "$test.lean.ending" "./$test.native" \
    ${args[@]+"${args[@]}"} < "$input" > "$test.expected" \
    2> "$test.lean.stderr" || return 1
  expected=$(cat "$test.lean.ending") || return 1
  case $expected in
    "exit "*) ;;
    *)
      echo "  $test (Lean): ./$test.native" \
        "$(describe_ending "$timeout" "$expected");" \
        "see $work/$test.lean.stderr"
      return 1 ;;
  esac
  # run_stress.sh also compares with $test.expected.
  if [ -n "$own_stdout" ]; then
    mv "$test.expected" "$test.lean.stdout" || return 1
    cp "$here/$own_stdout" "$test.expected" || return 1
  fi
  read -r -a files <<< "$(objects "$test" | unique)" || return 1
  logged "$test (link): ocamlopt -o $test.exe" "$work/$test.link.log" \
    "${ocamlopt[@]}" "${flags[@]}" -o "$test.exe" ${libs[@]+"${libs[@]}"} \
    "${files[@]}" ${client[@]+"${client[@]}"} || return 1
  run_limited "$timeout" "$test.ending" "./$test.exe" \
    ${args[@]+"${args[@]}"} < "$input" > "$test.actual" 2> "$test.stderr" \
    || return 1
  actual=$(cat "$test.ending") || return 1
  if [ "$actual" != "$expected" ]; then
    echo "  $test (run): ./$test.exe $(describe_ending "$timeout" "$actual")," \
      "expected $expected as with Lean; see $work/$test.stderr and" \
      "$work/$test.lean.stderr"
    return 1
  fi
  if ! diff "$test.expected" "$test.actual" > "$test.diff"; then
    echo "  $test (run): standard output differs from" \
      "${own_stdout:-$leans};" \
      "see $work/$test.diff"
    return 1
  fi
  # run_stress.sh also compares with $test.stderr.wanted.
  if [ -n "$own_stderr" ]; then
    normalise_stderr "$test" "$here/$own_stderr" \
      > "$test.stderr.wanted" || return 1
  else
    normalise_stderr "$test" "$test.lean.stderr" > "$test.stderr.wanted" \
      || return 1
  fi
  normalise_stderr "$test" "$test.stderr" > "$test.stderr.normalised" \
    || return 1
  if ! diff "$test.stderr.wanted" "$test.stderr.normalised" \
      > "$test.stderr.diff"
  then
    echo "  $test (run): standard error differs from" \
      "${own_stderr:-$leans};" \
      "see $work/$test.stderr.diff"
    return 1
  fi
  # For run_stress.sh: how the program ended under Lean. At this point the
  # compiled program is known to end in the same way and print the same
  # output.
  echo "$expected" > "$test.expected.status" || return 1
}

# Prints the reason why a test cannot run with the Lean in use, or does not
# run with the settings in use, if that is the case. The runtime reports the
# version of the release of Lean named in lean/tools/lean-toolchain (see
# "Version" in LEAN-SEMANTIC-DIFFERENCES.md). A Lean built from source
# reports another version, so Versions passes only with that release.
unrunnable() {
  local release
  case $1 in
    Importall)
      if [ -z "${LEAN_TEST_IMPORT_ALL:-}" ]; then
        echo "it compiles most of Lean's library, which takes about an" \
          "hour; set LEAN_TEST_IMPORT_ALL to run it"
      fi ;;
    Versions)
      release=$(sed 's/.*://' "$here/../../../../lean/tools/lean-toolchain")
      case $("$lean" --version) in
        *[\ -]"${release#v}",*) ;;
        *) echo "$lean is not the release $release of Lean, the version of" \
             "which the runtime reports" ;;
      esac ;;
  esac
}

failed=0
for test in "$@"; do
  reason=$(unrunnable "$test")
  if [ -n "$reason" ]; then
    echo "SKIP $test: $reason"
  elif run_test "$test"; then
    echo "PASS $test"
  else
    echo "FAIL $test"
    failed=1
  fi
done
exit $failed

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

# Checks that run.sh, which only compares the output of programs, cannot
# express. They cover how the driver compiles and links Lean modules, and
# what OxCaml code can do through the interfaces that it sees.
#
# Usage: run_driver_checks.sh WORK_DIR
#
# Environment: OCAMLOPT, LEAN, LEAN_TEST_LIBS and LEAN_TEST_TIMEOUT, as for
# run.sh.
#
# The checks run in WORK_DIR/driver_checks. As in run.sh, the code compiled
# from Lean's libraries is kept in WORK_DIR/_lean. The output of each command
# run by a check is written to a separate file in WORK_DIR/driver_checks,
# named after the check.
#
# A check that cannot run on this machine, or that has a case that cannot,
# is reported as SKIP with the reason, and does not change the exit status.

# The checks are called through the list [checks], which shellcheck does not
# follow.
# shellcheck disable=SC2329
set -eu -o pipefail

if [ $# -ne 1 ]; then
  echo "usage: $0 WORK_DIR" >&2
  exit 2
fi
work=$1
here=$(cd "$(dirname "$0")" && pwd)
. "$here/common.sh"
read_settings || exit 2
flags=(-O3 -I ../_lean -lean-dir ../_lean -lean "$lean")
# The options of a link: [flags], then the libraries of LEAN_TEST_LIBS.
link_flags=("${flags[@]}" ${libs[@]+"${libs[@]}"})

mkdir -p "$work/driver_checks"
cd "$work/driver_checks"

# Each check is a function, run by run_check in a subshell under set -e, so
# that any command of the check that fails ends the check. A function that a
# check calls must therefore not be called as the condition of an if, or in a
# list with && or ||, where bash ignores set -e. [check] is the name of the
# running check.

# Sets [log] to the name of a new file for the output of a command of the
# check. The name is made of the name of the check, the number of the
# command and NAME.
logs=0
new_log() {
  logs=$((logs + 1))
  log=$check.$logs.$1
  # Files left under that name by an earlier run of the script.
  rm -f "$log" "$log".*
}

compile() {
  local log status=0
  new_log compile.log
  "${ocamlopt[@]}" "${flags[@]}" "$@" > "$log" 2>&1 || status=$?
  if [ "$status" != 0 ]; then
    echo "  $check: ocamlopt $* exited $status, expected 0; see $PWD/$log"
    return 1
  fi
}

# Runs ocamlopt as [compile] does, with the libraries of LEAN_TEST_LIBS before
# the arguments.
link() {
  compile ${libs[@]+"${libs[@]}"} "$@"
}

# Runs a command that must exit with a nonzero status and print a diagnostic
# containing the given text.
fails_with() {
  local text=$1 log ending
  shift
  new_log failure.log
  run_limited "$timeout" "$log.ending" "$@" > "$log" 2>&1
  ending=$(cat "$log.ending")
  case $ending in
    "exit 0" | signal* | timeout | not*) ;;
    *) if grep -q -F -e "$text" "$log"; then return 0; fi ;;
  esac
  echo "  $check: $* $(describe_ending "$timeout" "$ending"), expected a" \
    "nonzero exit and a diagnostic containing \"$text\"; see $PWD/$log"
  return 1
}

# Prints the text of the error that the compiler reports for a use of an
# interface: a value of another type than the one expected (type), a
# function where a pure function is expected (function), or a record field
# (field), a constructor (constructor) or a value (value) that the interface
# does not have, or a value of a private type that OxCaml code builds
# (private).
error_text() {
  case $1 in
    type) echo "but an expression was expected of type" ;;
    function) echo "This expression should not be a function" ;;
    field) echo "Unbound record field" ;;
    constructor) echo "Unbound constructor" ;;
    value) echo "Unbound value" ;;
    private) echo "Cannot create values of the private type" ;;
  esac
}

# Runs a command that must succeed and print a diagnostic containing the
# given text.
succeeds_with() {
  local text=$1 log
  shift
  new_log warning.log
  if "$@" > "$log" 2>&1 && grep -q -F -e "$text" "$log"; then
    return 0
  fi
  echo "  $check: $* failed, or did not print \"$text\"; see $PWD/$log"
  return 1
}

# Runs ./EXE with the given arguments. The program must exit with STATUS and
# print exactly EXPECTED on standard output, where EXPECTED is interpreted
# with the escapes of printf (\n).
runs() {
  local exe=$1 status=$2 expected=$3 log out ending
  shift 3
  new_log "$exe.out"
  out=$log
  printf '%b' "$expected" > "$out.expected"
  run_limited "$timeout" "$out.ending" "./$exe" "$@" < /dev/null \
    > "$out" 2> "$out.stderr"
  ending=$(cat "$out.ending")
  if [ "$ending" != "exit $status" ] || ! cmp -s "$out.expected" "$out"; then
    echo "  $check: $exe${*:+ $*} $(describe_ending "$timeout" "$ending")," \
      "stdout \"$(escaped < "$out")\"; expected exit $status, stdout" \
      "\"$(escaped < "$out.expected")\"; see $PWD/$out.stderr"
    return 1
  fi
}

# Copies standard input to standard output, escaping backslashes and
# newlines.
escaped() {
  perl -0777 -p -e 's/\\/\\\\/g; s/\n/\\n/g'
}

# Records that the running check cannot run, or cannot run one of its cases,
# and why. The check is then reported as skipped, and not as passed. The
# reasons are kept in a file, since the check runs in a subshell.
skip() {
  echo "$*" >> "$check.skipped"
}

# A command that runs a command in a directory: "${in_dir[@]}" DIR COMMAND
# [ARGUMENT...]. It is a command, and not a function, so that fails_with can
# run it.
in_dir=(sh -c 'cd "$1" && shift && exec "$@"' sh)

# Builds the Lean library for the checks of -lean-library. The library is
# built once in each run of the script, in WORK_DIR/driver_checks, under a
# name used only by these checks, because a library left by an earlier run
# may have been built by another compiler. The library is small, so that it
# builds quickly (Init is much larger). The Lean modules of the checks
# therefore start with prelude and import only modules of the library.
# The file checks_lean_library.made, removed when the script starts, records
# that this run has built the library.
make_test_library() {
  if [ -f checks_lean_library.made ] \
      && [ -f checks_lean_library/COMPLETE ]; then
    return 0
  fi
  if [ -d checks_lean_library ]; then
    chmod -R u+w checks_lean_library
  fi
  rm -rf checks_lean_library
  if ! "${ocamlopt[@]}" -lean "$lean" -lean-make-library checks_lean_library \
      -lean-modules Init.Data.Repr > make_library.log 2>&1; then
    echo "  making the library checks_lean_library failed; see" \
      "$PWD/make_library.log"
    return 1
  fi
  : > checks_lean_library.made
}

# Prints the paths of the files below a directory, relative to it.
files_below() {
  (cd "$1" && find . -type f | sed 's|^\./||' | sort)
}

# Runs ocamlopt in a directory, as [compile] does in this one.
compile_in() {
  local dir=$1 log
  shift
  new_log compile.log
  if ! (cd "$dir" && "${ocamlopt[@]}" "$@") > "$log" 2>&1; then
    echo "  $check: ocamlopt $* in $dir failed; see $PWD/$log"
    return 1
  fi
}

# Prints the names of the eight files written in the directory of P when the
# Lean module A.B is compiled to P, together with the source of the module.
module_files() {
  local unit=$1 path=$2 extension
  for extension in cmi cmx lcnf lean-deps lean-user mli o; do
    echo "$unit.$extension"
  done
  echo "$path.lean"
  echo "$path.olean"
}

# With the Lean directory too, the record of a unit identifies its
# compilation and the compilations that the unit needs. A unit depends on
# what Lean reads of the modules that its module imports, such as the
# positions of the fields of a structure, and the .cmi and .cmx files of the
# imported unit need not change when that changes. Here two fields of a
# structure change places, under -opaque. The link rejects the importer
# until it is compiled again, and so does the compilation of a module that
# imports both. A file of a needed unit in the Lean directory that is not
# the file that the compilation of the unit wrote is an error: here the
# .lean-deps file of an earlier compilation, from which the driver would
# render the type of the importer's value under another name.
check_compilations_in_lean_directory() {
  cat > Fielddetails.lean <<END
prelude
import Init.Prelude
structure Detail where
  given : String
  family : String
  valid : True
@[noinline] def detail (x y : String) : Detail := ⟨x, y, True.intro⟩
END
  cat > Fieldview.lean <<END
prelude
import Fielddetails
def getGiven (d : Detail) : String := d.given
def showGiven (x y : String) : String := (detail x y).given
END
  cat > field_client.ml <<END
let () =
  Lean_program.start ();
  print_endline (Fieldview.get_given (Fielddetails.detail "Ada" "Lovelace"));
  print_endline (Fieldview.show_given "Ada" "Lovelace")
END
  compile -c -opaque Fielddetails.lean
  compile -c -opaque Fieldview.lean
  link -opaque Fielddetails.cmx Fieldview.cmx field_client.ml -o fields.exe
  runs fields.exe 0 'Ada\nAda\n'
  cp Fielddetails.cmx Fielddetails.first.cmx
  cat > Fielddetails.lean <<END
prelude
import Init.Prelude
structure Detail where
  family : String
  given : String
  valid : True
@[noinline] def detail (x y : String) : Detail := ⟨y, x, True.intro⟩
END
  compile -c -opaque Fielddetails.lean
  if ! cmp -s Fielddetails.first.cmx Fielddetails.cmx; then
    echo "  $check: the two compilations of Fielddetails do not have the" \
      "same .cmx file, so OxCaml's own check could reject the link"
    return 1
  fi
  fails_with "another compilation of the Lean module of unit Fielddetails" \
    "${ocamlopt[@]}" "${link_flags[@]}" -opaque Fielddetails.cmx \
      Fieldview.cmx field_client.cmx -o fields.exe
  printf '%s\n' prelude 'import Fieldview' 'import Fielddetails' \
    'def both (x y : String) : String := showGiven x y' > Fieldboth.lean
  fails_with "the Lean unit Fieldview was compiled against another" \
    "${ocamlopt[@]}" "${flags[@]}" -opaque -c Fieldboth.lean
  compile -c -opaque Fieldview.lean
  compile -c -opaque Fieldboth.lean
  link -opaque Fielddetails.cmx Fieldview.cmx field_client.ml -o fields.exe
  runs fields.exe 0 'Ada\nAda\n'
  printf '%s\n' prelude 'import Init.Prelude' 'structure Person where' \
    '  given : String' '  family : String' > Fieldcards.lean
  compile -c Fieldcards.lean
  cp ../_lean/Fieldcards.lean-deps Fieldcards.first.lean-deps
  printf '%s\n' 'structure person where' '  family : String' \
    '  given : String' >> Fieldcards.lean
  compile -c Fieldcards.lean
  cp ../_lean/Fieldcards.lean-deps Fieldcards.second.lean-deps
  printf '%s\n' prelude 'import Fieldcards' \
    'def sample : Person := ⟨"Ada", "Lovelace"⟩' > Fielduse.lean
  cp Fieldcards.first.lean-deps ../_lean/Fieldcards.lean-deps
  fails_with "Fieldcards.lean-deps, a file of the Lean unit Fieldcards, is" \
    "${ocamlopt[@]}" "${flags[@]}" -c Fielduse.lean
  cp Fieldcards.second.lean-deps ../_lean/Fieldcards.lean-deps
  compile -c Fielduse.lean
  echo 'let () = print_endline Fielduse.sample.given' > field_use_client.ml
  link Fieldcards.cmx Fielduse.cmx field_use_client.ml -o fielduse.exe
  runs fielduse.exe 0 'Ada\n'
}

# The checks, in the order in which they run. Some use files that an earlier
# check has left.
checks=(
  compilations_in_lean_directory
)

# Runs the check NAME and reports how it ended. A failure sets [failed] to 1.
# run_check must not be called as a condition, where set -e would have no
# effect in the subshell either.
run_check() {
  local check=$1 status reason reasons=
  rm -f "$check.skipped"
  set +e
  (set -e; "check_$check")
  status=$?
  set -e
  if [ "$status" != 0 ]; then
    echo "FAIL $check"
    failed=1
    return 0
  fi
  if [ -f "$check.skipped" ]; then
    while IFS= read -r reason; do
      reasons=${reasons:+$reasons; }$reason
    done < "$check.skipped"
    echo "SKIP $check: $reasons"
  else
    echo "PASS $check"
  fi
}

# Every function check_NAME is in [checks], once.
if [ "$(declare -F | sed -n 's/^declare -f check_//p' | sort)" \
     != "$(printf '%s\n' "${checks[@]}" | sort)" ]; then
  echo "$0: the list of checks is not the set of functions check_*" >&2
  exit 2
fi

rm -f checks_lean_library.made
rm -f checks_lean_export.made checks_lean_units.made
failed=0
for check in "${checks[@]}"; do
  run_check "$check"
done
exit $failed

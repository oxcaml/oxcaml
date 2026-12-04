#!/bin/sh

# Helper for test_lists.ml: runs targets of the testsuite's Makefile, most
# of them on lists of tests. A list that is not well formed must fail
# before any test runs.

testsuite="$1"
here=$(pwd)
id="test-lists-$$"

# The options and the variables of the make that runs this test are not
# for the ones started here.
unset MAKEFLAGS MFLAGS MAKELEVEL DIR TEST LIST FILE PROMOTE TEST_VARIANTS

run_make () {
  ${MAKE:-make} -C "$testsuite" --no-print-directory \
    TEST_ID="$id" TESTLOG="$here/log" "$@" > output 2>&1
}

# must_fail <text> <make arguments>: the make fails, and says <text>
must_fail () {
  text="$1"
  shift
  if run_make "$@"; then
    echo "make $* succeeded:"
    cat output
    exit 1
  fi
  if ! grep -q -F "$text" output; then
    echo "make $* failed without saying '$text':"
    cat output
    exit 1
  fi
}

# must_pass <make arguments>: the make succeeds
must_pass () {
  if ! run_make "$@"; then
    echo "make $* failed:"
    cat output
    exit 1
  fi
}

# A directory of tests for the lists below: it has three tests, a directory
# with one more test and a directory without tests. ocamltest does not look
# into it when it searches the directory above, because of its name. It
# goes away with this script, and so does the directory that the makes
# started here build tests in, which is named after their TEST_ID.
tests="tests/tool-ocamltest/_test-lists-$$"
trap 'rm -rf "$testsuite/$tests" "$testsuite/_ocamltest.$id"' EXIT
mkdir -p "$testsuite/$tests/empty" "$testsuite/$tests/inner"
# This one starts the testsuite's makefile on a test, as this script does,
# with a log of its own: it must not write into the log of the run that it
# is part of. Nor may its make take the codegen variant of that run for its
# own: the variable that selects it is not in the environment of a test.
cat > "$testsuite/$tests/runs_one.ml" <<'TEST'
(* TEST
 script = "sh ${test_source_directory}/runs_one.sh ${ocamlsrcdir}/testsuite";
 script;
*)
TEST
cat > "$testsuite/$tests/runs_one.sh" <<'SCRIPT'
if [ -n "${CODEGEN_VARIANT+set}" ]; then
  echo "in the environment of a test:" \
    "CODEGEN_VARIANT=${CODEGEN_VARIANT-}"
  exit 1
fi
unset MAKEFLAGS MFLAGS MAKELEVEL DIR TEST LIST FILE PROMOTE
here=$(pwd)
tests=${test_source_directory#"$1"/}
trap 'rm -rf "$1/_ocamltest.runs-one-$$"' EXIT
${MAKE:-make} -C "$1" --no-print-directory one \
  TEST="$tests/inner/also_passes.ml" TEST_ID="runs-one-$$" \
  TESTLOG="$here/log" > output 2>&1
SCRIPT
cat > "$testsuite/$tests/inner/also_passes.ml" <<'TEST'
(* TEST
 script = "true";
 script;
*)
TEST
cat > "$testsuite/$tests/passes.ml" <<'TEST'
(* TEST
 script = "true";
 script;
*)
TEST
# This one starts a make, whose recipe must see the OCAMLPARAM of the test.
cat > "$testsuite/$tests/starts_make.ml" <<'TEST'
(* TEST
 set OCAMLPARAM = "_,from-the-test=1";
 script = "${MAKE} -f ${test_source_directory}/starts_make.mk";
 script;
*)
TEST
cat > "$testsuite/$tests/starts_make.mk" <<'MAKEFILE'
check:
	@case "$$OCAMLPARAM" in \
	   *from-the-test*) ;; \
	   *) echo "OCAMLPARAM=$$OCAMLPARAM in the recipe"; exit 1;; \
	 esac
MAKEFILE

list_targets=list
if echo | parallel --gnu --no-notice > /dev/null 2>&1; then
  list_targets="list list-parallel"
fi

# refused <text> <line of a list>...: the list is refused, with <text>
refused () {
  text="$1"
  shift
  printf '%s\n' "$@" > refused.list
  for target in $list_targets; do
    must_fail "$text" "$target" FILE="$here/refused.list"
  done
}

for target in $list_targets; do
  must_fail "does not exist" "$target" FILE="$here/no-such-list"
done
refused "names no directory"
refused "names no directory" "   " "  "
refused "is not a directory" "$tests" "tests/no-such-directory"
refused "is not of the form" "$tests" "lib"
refused "is not of the form" "tests"
refused "is not of the form" "."
refused "is not of the form" "/usr"
refused "is not of the form" "./"
refused "is not of the form" "tests/../$tests"
refused "is not of the form" "$tests $tests/inner"
refused "is not of the form" "$tests	$tests/inner"
refused "is not a directory" "tests/*"
refused "2 times" "$tests" "./$tests/"
refused "is inside" "$tests" "$tests/empty"
refused "has no test" "$tests/empty"

# A directory without tests is not a successful run of no test either.
must_fail "No test ran" one DIR="$tests/empty"

# A list as install_for_test writes them is accepted, with blanks before
# the names, and so is a name as the completion of a shell leaves it. Its
# run is a whole run, with and without GNU parallel: 'report' and
# 'promote-failed' find its log.
echo "  ./$tests/" > accepted.list
for target in $list_targets; do
  rm -f log log.one
  must_pass "$target" FILE="$here/accepted.list"
  if ! grep -q "4 tests passed" output; then
    echo "make $target did not run the tests of the list:"
    cat output
    exit 1
  fi
  must_pass report
  must_pass promote-failed
done

# An ocamltest that fails where it is asked for the tests of a list has
# said why. The list is not taken for one whose directories have no test.
cat > no-ocamltest.sh <<'SCRIPT'
echo "ocamltest does not start" >&2
exit 2
SCRIPT
for target in $list_targets; do
  must_fail "ocamltest does not start" "$target" \
    FILE="$here/accepted.list" ocamltest="sh $here/no-ocamltest.sh"
  if grep -q "has no test" output; then
    echo "make $target takes an ocamltest that fails for a list without tests:"
    cat output
    exit 1
  fi
done

# The list of all the tests of a directory is made of the directories
# under it that have tests. A directory without tests is left out of it,
# as one whose tests were all deleted is left out of the list of the
# whole suite, and the list is one that the targets accept.
if ! ${MAKE:-make} -C "$testsuite" -s --no-print-directory \
       test-dirs DIR="$tests" > generated.list 2> output
then
  echo "make test-dirs DIR=$tests failed:"
  cat output
  exit 1
fi
if [ "$(cat generated.list)" != "$tests/inner" ]; then
  echo "make test-dirs DIR=$tests names other directories than $tests/inner:"
  cat generated.list
  exit 1
fi
# The directory may be given as the completion of a shell leaves it.
if ! ${MAKE:-make} -C "$testsuite" -s --no-print-directory \
       test-dirs DIR="./$tests//" > slashes.list 2> output \
   || ! cmp -s generated.list slashes.list
then
  echo "make test-dirs DIR=./$tests// does not give the list of DIR=$tests:"
  cat output slashes.list
  exit 1
fi
for target in $list_targets; do
  must_pass "$target" FILE="$here/generated.list"
  if ! grep -q "1 tests passed" output; then
    echo "make $target did not run the test of the generated list:"
    cat output
    exit 1
  fi
done

# The variable that selects a codegen variant for a run is for that run:
# the test that starts a make does not find it in its environment. The
# variant named here is base, which every tree can test.
must_pass one TEST="$tests/runs_one.ml" CODEGEN_VARIANT=base

# A variable given on the command line of the testsuite's make does not
# replace, in a make that a test starts, the value that the test has for
# it.
must_pass one TEST="$tests/starts_make.ml" \
  OCAMLPARAM=_,from-the-command-line=1

# Here it is ocamltest that fails, on the directory that it is asked to
# search.
must_fail "Unexpected error in the test infrastructure" all-no-such-directory

# The rest is for a test tree inside a tree that has the test-variants
# targets. test-variants-no-rebuild is run on variants of its own, with
# pass.sh for the make of the passes: a pass writes a summary that names
# the arguments of that make, but the pass of "silent" ends with a line
# that only starts like a summary, and the passes of "failing" and
# "erroring" list a test and fail.
root="$testsuite/../.."
[ -f "$root/Makefile.common-ox" ] || exit 0
cat > pass.sh <<'SCRIPT'
variant=${3#CODEGEN_VARIANT=}
echo "Running tests for $variant"
case "$variant" in
  silent) echo "Summary: none"; exit 0;;
  failing) printf 'List of failed tests:\n    tests/failing.ml\n\n';;
  erroring) printf 'List of unexpected errors:\n    tests/erroring.ml\n\n';;
esac
printf 'Summary:\n     1 tests passed\n'
echo "pass: $*"
case "$variant" in failing|erroring) exit 1;; esac
SCRIPT
mkdir "pass outputs"
# The makefile of the tree has "/usr/bin/env bash" for its shell. A build
# of a tree where that does not exist names another one on the command
# line of its make, which the makes that a test starts do not see: they
# are given the shell here. It is given -e, as such a shell may be: the
# target must report every pass all the same.
shell=$(command -v bash) || shell=/bin/sh
# variants <status> <make argument>...: runs the target; it must succeed
# (<status> is 0) or fail (1)
variants () {
  expected="$1"
  shift
  status=0
  ${MAKE:-make} -C "$root" -s --no-print-directory SHELL="$shell -e" \
    test-variants-no-rebuild MAKE="sh $here/pass.sh" \
    built_codegen_variants="a b failing erroring silent z" \
    test_variants_out="$here/pass outputs" "$@" > output 2>&1 || status=1
  if [ "$status" != "$expected" ]; then
    echo "make test-variants-no-rebuild $*: exit status $status," \
      "not $expected:"
    cat output
    exit 1
  fi
}
# says <count> <line>...: the output of the target has each of these lines
# <count> times
says () {
  count="$1"
  shift
  for line do
    if [ "$(grep -c -x -e "$line" output)" != "$count" ]; then
      echo "make test-variants-no-rebuild does not say '$line'" \
        "$count times:"
      cat output
      exit 1
    fi
  done
}
# pass <variant>: the line that the pass of <variant> ends its summary with
pass () {
  echo "pass: --no-print-directory test-no-rebuild CODEGEN_VARIANT=$1" \
    "TEST_ID=$1 TESTLOG=_log.$1"
}
# No variant to test is not a success, and a variant that the tree does
# not build is refused before any pass.
variants 1 TEST_VARIANTS=
says 1 ".*TEST_VARIANTS names no codegen variant.*"
variants 1 TEST_VARIANTS="a no-such-variant"
says 1 ".*does not build the codegen variant(s): no-such-variant"
says 0 "Running the testsuite.*"
# Each pass is test-no-rebuild for its variant, whatever CODEGEN_VARIANT
# the target is given, and once for a variant that is named twice. What it
# writes from its summary on is shown under the name of its output.
variants 0 TEST_VARIANTS="b a b" CODEGEN_VARIANT=no-such-variant
says 1 "==== Codegen variant a (.*/pass outputs/test-variants\.a\.out)" \
  "$(pass a)" "$(pass b)"
says 2 "Summary:"
says 0 "Running tests for a"
# A dry run runs no pass and leaves the outputs of the passes alone.
echo kept > "pass outputs/test-variants.a.out"
variants 0 -n TEST_VARIANTS="b a b"
says 0 "Running the testsuite.*"
if [ "$(cat "pass outputs/test-variants.a.out")" != kept ]; then
  echo "make -n test-variants-no-rebuild wrote the output of a pass"
  exit 1
fi
# By default the variants are the ones that the tree builds.
variants 0 built_codegen_variants="a b"
says 1 "$(pass a)" "$(pass b)"
# A pass that fails is shown with the tests that it lists, and the passes
# after it are run and shown too; the last one succeeds.
variants 1 TEST_VARIANTS="failing erroring z"
says 1 "    tests/failing.ml" "    tests/erroring.ml" "$(pass z)"
# A pass without a summary is a failure, whatever it returned; the end of
# its output is shown.
variants 1 TEST_VARIANTS="silent z"
says 1 "Running tests for silent" "Summary: none" \
  "The pass has no summary\." "$(pass z)"

#!/bin/sh
# Usage (from the root of the tree, configured --with-oxmut):
#   oxcaml/testsuite/tools/oxmut_check_rebuild.sh [TEST [ALIAS...]]
# Checks that building each coverage alias on its own (by default
# oxmut-report, oxmut-unhit and oxmut-html, see "Coverage" in
# HACKING.ox.adoc) reruns a test that was edited: for each alias, appends a
# comment to TEST (by default a test of testsuite/tests/coverage/typing), runs
# dune build @ALIAS and checks that the test's coverage record, <test>.hits,
# was rewritten. TEST is restored on exit. Uses $DUNE, or dune on the PATH.
set -u
test=${1:-testsuite/tests/coverage/typing/typing-misc/format_literals.ml}
[ $# -gt 0 ] && shift
aliases=${*:-oxmut-report oxmut-unhit oxmut-html}
dune=${DUNE:-dune}
hits=_build/default/testsuite/run/${test#testsuite/tests/}.hits
saved=$(mktemp) || exit
cp "$test" "$saved"
trap 'cp "$saved" "$test"; rm -f "$saved"' EXIT
# Without OXMUT_REPORT_TESTS and OXMUT_REPORT_UNIT_TESTS, the aliases cover
# all the tests
unset OXMUT_REPORT_TESTS OXMUT_REPORT_UNIT_TESTS
status=0
n=0
for alias in $aliases; do
  n=$((n + 1))
  cp "$saved" "$test"
  printf '\n(* oxmut_check_rebuild %d *)\n' "$n" >>"$test"
  marker=$(mktemp) || exit
  sleep 1
  "$dune" build "@$alias" >/dev/null 2>&1
  if [ "$hits" -nt "$marker" ]; then
    echo "ok: dune build @$alias reran $test"
  else
    echo "FAILED: dune build @$alias did not rerun $test ($hits not rewritten)"
    status=1
  fi
  rm -f "$marker"
done
exit $status

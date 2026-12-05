#!/bin/sh
# Usage: quiet.sh TEST ARGS...
# Runs TEST, showing its stderr only if it fails: many of the tests exercise
# error paths of the type checker, which print warnings and fatal errors on
# stderr. Used by the dune files that coverage_dune.py writes.
test=$1
shift
case $test in
  */*) ;;
  *) test=./$test ;;
esac
err=$(mktemp) || exit
"$test" "$@" 2>"$err"
status=$?
[ "$status" -eq 0 ] || cat "$err" >&2
rm -f "$err"
exit "$status"

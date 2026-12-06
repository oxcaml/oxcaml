#!/bin/sh
# Usage: oxmut_report.sh MAKEFILE_CONFIG EXE... -- HITS...
#        oxmut_report.sh -list MAKEFILE_CONFIG EXE... --
# Writes the coverage report (see "Coverage" in HACKING.ox.adoc) of the
# instrumented executables EXE by the tests whose coverage records are HITS:
# the total, the report of the oxmut tool that MAKEFILE_CONFIG names
# (configure --with-oxmut), with the flags OXMUT_REPORT_FLAGS (e.g. -tests),
# and the tests that recorded no coverage. With -list, writes the points of
# EXE instead (oxmut list), for oxmut_annotate.
set -u
list=false
if [ "$1" = -list ]; then
  list=true
  shift
fi
oxmut=$(sed -n 's/^oxmut = *//p' "$1")
shift
if [ -z "$oxmut" ]; then
  echo 'oxmut-report: configure --with-oxmut first' \
    '(see "Coverage" in HACKING.ox.adoc)' >&2
  exit 1
fi
exes=
while [ "$1" != -- ]; do
  exes="$exes -exe $1"
  shift
done
shift
# shellcheck disable=SC2086
if $list; then exec "$oxmut" list $exes; fi
report=$(mktemp) || exit
trap 'rm -f "$report"' EXIT
# shellcheck disable=SC2086
"$oxmut" report $exes ${OXMUT_REPORT_FLAGS:-} "$@" >"$report" || exit
awk '/: [0-9]+\/[0-9]+ points hit$/ {
       split($2, a, "/"); hit += a[1]; total += a[2] }
     END {
       printf "Total: %d/%d points hit (%.2f%%), %d unhit\n",
         hit, total, total ? 100 * hit / total : 100, total - hit }' \
  "$report"
# The tests that recorded no coverage: their records have only the line that
# names the test
awk 'FNR == 1 { files[++n] = FILENAME }
     /^#test\t/ { name[FILENAME] = substr($0, 7) }
     !/^#/ { records[FILENAME]++ }
     END {
       for (i = 1; i <= n; i++)
         if (!records[files[i]]) unrecorded[++u] = name[files[i]]
       printf "Tests: %d, of which %d recorded no coverage\n", n, u
       while ((getline line < report) > 0) print line
       if (u) print "Tests that recorded no coverage"
       for (i = 1; i <= u; i++) print "  " unrecorded[i]
     }' report="$report" "$@"

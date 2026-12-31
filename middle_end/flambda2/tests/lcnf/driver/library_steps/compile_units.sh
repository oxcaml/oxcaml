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

# compile_units.sh DIR
# Compiles each unit of the export small_export with -lean-library-unit, each
# by a process of its own and four at a time, a unit after those on which it
# depends. The units are compiled twice. The first time, the compiled files
# are named after the unit, in DIR/obj, where the files of the other units
# are found. The second time, they are named with a lower-case first letter,
# in DIR/low. The files of the other units are then found through
# manifests, which list the .cmi and .cmx files of the units on which the
# unit depends directly as visible entries, and those of the units on which
# these depend as hidden entries. Each line of DIR/levels has the level of a
# unit, its name and its lower-case name, in the order of the compilations.
# The output of the two compilations of UNIT is in DIR/UNIT.log.
# DIR/written lists the files of the export that the compilations wrote: a
# check requires that there are none.
#
# The script is run by the rule of small_units (see dune), in the directory
# that contains small_export.
set -eu
steps=$1
mkdir -p "$steps/obj" "$steps/low" "$steps/manifests"
: > "$steps/started"
# Writes the level of each unit, which is greater than those of the units
# on which it depends, and the two manifests of each unit.
awk -v dir="$steps" '
  function lower(unit) {
    return tolower(substr(unit, 1, 1)) substr(unit, 2)
  }
  function entries(unit, file,    name) {
    name = lower(unit)
    print "f " name ".cmi " dir "/low/" name ".cmi" > file
    print "f " name ".cmx " dir "/low/" name ".cmx" > file
  }
  {
    unit = substr($1, 1, length($1) - 1)
    level[unit] = 0
    split("", direct)
    split("", indirect)
    visible = dir "/manifests/" unit ".visible"
    hidden = dir "/manifests/" unit ".hidden"
    printf "" > visible
    printf "" > hidden
    for (i = 2; i <= NF; i++) {
      direct[$i] = 1
      entries($i, visible)
      if (level[$i] >= level[unit]) level[unit] = level[$i] + 1
    }
    needed[unit] = ""
    for (i = 2; i <= NF; i++) {
      count = split($i " " needed[$i], units, " ")
      for (j = 1; j <= count; j++) {
        if (units[j] in indirect) continue
        indirect[units[j]] = 1
        needed[unit] = needed[unit] " " units[j]
        if (!(units[j] in direct)) entries(units[j], hidden)
      }
    }
    close(visible)
    close(hidden)
    print level[unit], unit, lower(unit)
  }' small_export/UNITS | sort -n -s -k 1,1 > "$steps/levels"
export MANIFEST_FILES_ROOT=.
current=-1
pids=
running=0
failed=0
while read -r level unit lower; do
  if [ "$level" != "$current" ] || [ "$running" -ge 4 ]; then
    for pid in $pids; do wait "$pid" || failed=1; done
    pids=
    running=0
    current=$level
  fi
  (ocamlopt_lean -c -lean-library-unit -I "$steps/obj" \
      -o "$steps/obj/$unit.cmx" "small_export/$unit.lcnf" \
    && ocamlopt_lean -c -nocwd -lean-library-unit \
      -I-manifest "$steps/manifests/$unit.visible" \
      -H-manifest "$steps/manifests/$unit.hidden" \
      -o "$steps/low/$lower.cmx" "small_export/$unit.lcnf"
  ) > "$steps/$unit.log" 2>&1 &
  pids="$pids $!"
  running=$((running + 1))
done < "$steps/levels"
for pid in $pids; do wait "$pid" || failed=1; done
if [ "$failed" != 0 ]; then
  echo "compiling the units of small_export failed:" >&2
  cat "$steps"/*.log >&2
  exit 1
fi
find small_export -newer "$steps/started" > "$steps/written"
rm "$steps/started"

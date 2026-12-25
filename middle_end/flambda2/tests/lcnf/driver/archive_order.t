The order of the units in the archive of Lean's libraries, which is their
order of initialisation, depends only on the set of units. Every unit comes
after the units that it depends on. Rebuilding the archive from a list of
the units in a different order (the reverse) produces the same order in
the archive.

  $ archived_units() {
  >   ar t "$1" > archive.members
  >   grep '\.o$' archive.members | sed 's/\.o$//'
  > }
  $ echo 'def probe : Nat := 1' > Orderprobe.lean
  $ ocamlopt_lean -O3 -I _lean -c Orderprobe.lean
  $ archived_units _lean/lean_lib.a > archive.first
  $ test $(wc -l < archive.first) -ge 2

_lean/LIBRARY lists exactly the units of the archive.

  $ sort _lean/LIBRARY > LIBRARY.sorted
  $ sort archive.first | cmp - LIBRARY.sorted

The units of the OxCaml library lean_lib.cmxa are in the same order.

  $ ocamlobjinfo.opt _lean/lean_lib.cmxa > cmxa.info
  $ sed -n 's/^Name: //p' cmxa.info > cmxa.units
  $ cmp archive.first cmxa.units

Every unit comes after the units of the modules that its module imports.
Unit names start with a capital letter. A single process reads the archive.
With two processes joined by a pipe, the reader could exit on finding the
import before the writer had written everything, and the signal that then
stops the writer would make the pipeline fail. In the .lean-deps file of a
unit, the imports end where the description of the interface starts.

  $ while read -r unit; do
  >   if ! imports=$(sed '/^(/,$d; s/\./__/g' "_lean/$unit.lean-deps"); then
  >     echo "$unit: cannot read _lean/$unit.lean-deps"
  >   fi
  >   for import in $imports; do
  >     import=$(echo "$import" | cut -c1 | tr a-z A-Z)$(echo "$import" \
  >       | cut -c2-)
  >     if ! awk -v unit="$unit" -v import="$import" '
  >         $0 == import { found = 1 }
  >         $0 == unit { exit }
  >         END { exit !found }' archive.first
  >     then
  >       echo "$unit: $import missing or not earlier in _lean/lean_lib.a"
  >     fi
  >   done
  > done < archive.first

The reversed list must differ from the list, or the second compilation
would not change the order of its input.

  $ sort -r _lean/LIBRARY > LIBRARY.reversed
  $ cmp -s LIBRARY.reversed _lean/LIBRARY
  [1]
  $ mv _lean/lean_lib.a lean_lib.first.a
  $ mv LIBRARY.reversed _lean/LIBRARY
  $ ocamlopt_lean -O3 -I _lean -c Orderprobe.lean
  $ archived_units _lean/lean_lib.a > archive.second
  $ cmp archive.first archive.second

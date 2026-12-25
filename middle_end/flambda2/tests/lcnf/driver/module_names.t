A component of the name of a module is a string, even one made only of
digits. A module is rejected if a component of its name is not an
identifier, or would allow another module to have the same unit. The
message names the module and the unit, and explains what to do. Two
modules whose names differ only in the case of their first letter have
the same unit. The second to be compiled is rejected, with a message that
names both.

  $ mkdir -p named/Year named/Left__Right
  $ echo 'def Year.number : Nat := 2022' > named/Year/2022.lean
  $ printf '%s\n' 'import Year.«2022»' \
  >   'def Year.text : String := s!"year {Year.number}"' > named/Year/Text.lean
  $ printf '%s\n' 'import Year.Text' \
  >   'def main : IO Unit := IO.println Year.text' > named/Year/Print.lean
  $ ocamlopt_lean -O3 -I _lean -lean-root named named/Year/2022.lean \
  >   named/Year/Text.lean named/Year/Print.lean -o year.exe
  $ ./year.exe
  year 2022
  $ echo 'def x : Nat := 1' > named/Left__Right/Inner.lean
  $ echo 'def x : Nat := 1' > named/Trailing_.lean
  $ echo 'def x : Nat := 1' > named/Odd-name.lean
  $ ocamlopt_lean -O3 -I _lean -lean-root named \
  >   -c named/Left__Right/Inner.lean > inner.log 2>&1
  [2]
  $ grep -o -F "module Left__Right.Inner maps to the OxCaml unit \
  > Left__Right__Inner, which could also be the unit of another module" \
  >   inner.log
  module Left__Right.Inner maps to the OxCaml unit Left__Right__Inner, which could also be the unit of another module
  $ ocamlopt_lean -O3 -I _lean -lean-root named -c named/Trailing_.lean \
  >   > trailing.log 2>&1
  [2]
  $ grep -o 'expected no component that starts or ends with an underscore' \
  >   trailing.log
  expected no component that starts or ends with an underscore

Such a unit could be that of a module of Lean's libraries, which a record
in the Lean directory would turn into a module of the user.

  $ test ! -e _lean/Left__Right__Inner.lean-user
  $ test ! -e _lean/Trailing_.lean-user
  $ ocamlopt_lean -O3 -I _lean -lean-root named -c named/Odd-name.lean \
  >   > odd.log 2>&1
  [2]
  $ grep -o 'module Odd-name maps to the OxCaml unit Odd-name; expected' \
  >   odd.log
  module Odd-name maps to the OxCaml unit Odd-name; expected
  $ echo '@[noinline] def x (n : Nat) : Nat := n + 1' > Twin.lean
  $ ocamlopt_lean -O3 -I _lean -c Twin.lean

On a file system that ignores the case of letters, these are one file.

  $ if [ -e twin.lean ]; then one_file=1; else one_file=; fi
  $ echo 'def x : Nat := 2' > twin.lean
  $ ocamlopt_lean -O3 -I _lean -c twin.lean > twin.log 2>&1
  [2]
  $ grep -o -F "the Lean modules twin and Twin both map to the OxCaml unit \
  > Twin, and _lean/Twin.mli is the interface generated for Twin" twin.log
  the Lean modules twin and Twin both map to the OxCaml unit Twin, and _lean/Twin.mli is the interface generated for Twin

The rejected module leaves the record of the first one as it was, so the
first one can still be imported. This is not checked on a file system that
ignores case.

  $ printf '%s\n' 'import Twin' 'def twice (n : Nat) : Nat := x (x n)' \
  >   > Twinuser.lean
  $ if [ -z "$one_file" ]; then
  >   ocamlopt_lean -O3 -I _lean -c Twinuser.lean
  > fi

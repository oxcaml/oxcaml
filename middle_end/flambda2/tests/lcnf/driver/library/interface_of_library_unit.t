With -lean-library, as with the Lean directory, a compilation fails if the
.cmi file that OxCaml finds for a unit of the library is neither the file
of the library nor a copy of it. The check covers each unit of the library
that the module needs, also through a user module. Here a project has an
OxCaml unit with the name of a unit of the library, whose type has the
constructors of Except in the other order, and only its .cmi file is in a
directory that -I names.

  $ mkdir project copy obj
  $ cat > project/Init__Prelude.ml <<END
  > type ('e, 'a) except = Ok of 'a | Error of 'e
  > END
  $ ocamlopt_lean -c project/Init__Prelude.ml
  $ rm project/Init__Prelude.ml project/Init__Prelude.cmx
  $ rm project/Init__Prelude.o
  $ cat > Uses.lean <<END
  > prelude
  > import Init.Prelude
  > def result : Except String String := .ok "cake"
  > @[noinline] def count (n : Nat) : Nat := Nat.succ n
  > END
  $ ocamlopt_lean -O3 -lean-library small_library -I project -c \
  >   -o obj/Uses.cmx Uses.lean > uses.log 2>&1
  [2]
  $ grep -o "needs the unit Init__Prelude of Lean's libraries" uses.log
  needs the unit Init__Prelude of Lean's libraries
  $ grep -o 'project/Init__Prelude.cmi, which OxCaml finds' uses.log
  project/Init__Prelude.cmi, which OxCaml finds
  $ grep -o 'is neither small_library/Init__Prelude.cmi nor a copy of it' \
  >   uses.log
  is neither small_library/Init__Prelude.cmi nor a copy of it

A copy of the file of the library is that file, and so is the file of the
library when -I names the library under another path.

  $ cp small_library/Init__Prelude.cmi copy
  $ ocamlopt_lean -O3 -lean-library small_library -I copy -c \
  >   -o obj/Uses.cmx Uses.lean
  $ ocamlopt_lean -O3 -lean-library small_library -I ./small_library -c \
  >   -o obj/Uses.cmx Uses.lean

The module Top names no declaration of the library: its unit refers to the
unit Uses alone. OxCaml can still read the .cmi file of the unit of the
library, for a type of Uses.

  $ cat > Top.lean <<END
  > prelude
  > import Uses
  > def top (n : Nat) : Nat := count n
  > END
  $ ocamlopt_lean -O3 -lean-library small_library -I project -I obj -c \
  >   -o obj/Top.cmx Top.lean > top.log 2>&1
  [2]
  $ grep -o "needs the unit Init__Prelude of Lean's libraries" top.log
  needs the unit Init__Prelude of Lean's libraries
  $ ocamlopt_lean -O3 -lean-library small_library -I obj -c \
  >   -o obj/Top.cmx Top.lean
  $ sed -n 1p obj/Top.lean-deps
  Uses

A directory that -I names before the library can have a .lean-deps file
with the name of a unit of the library. The module Sums needs the unit
Init__Prelude through the unit Init__Core of the library alone. The
dependencies of a unit of the library are read in the library, so the
.cmi file that OxCaml finds for Init__Prelude is still checked.

  $ cp small_library/Init__Prelude.lean-deps project
  $ cat > Sums.lean <<END
  > prelude
  > import Init.Core
  > def something : Sum String String := .inl "fruit"
  > END
  $ ocamlopt_lean -O3 -lean-library small_library -I project -c \
  >   -o obj/Sums.cmx Sums.lean > sums.log 2>&1
  [2]
  $ grep -o "needs the unit Init__Prelude of Lean's libraries" sums.log
  needs the unit Init__Prelude of Lean's libraries
  $ ocamlopt_lean -O3 -lean-library small_library -c -o obj/Sums.cmx \
  >   Sums.lean
  $ sed -n 1p obj/Sums.lean-deps
  Init.Core

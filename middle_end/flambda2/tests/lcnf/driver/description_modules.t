The interface of a unit is rendered from the description of a module of
that unit, and names a type of another unit from the description of the
module of that type. A file that describes another module, or that has two
descriptions, is an error that names the file. The exporter writes no such
file, so the check calls the renderer of the compiler on files written by
hand.

The program that calls the renderer is render_description.ml, which dune
builds with the libraries of the compiler.

  $ mkdir descriptions
  $ cat > descriptions/Mine.lean-deps <<'END'
  > Other.Place
  > (interface "Mine"
  > (type "Mine.Item" () abstract)
  > (value "Mine.first" () (declared "Mine" "Mine.Item"))
  > (value "Mine.second" () (declared "Other.Place" "Other.Item")))
  > END

The description of Other.Place starts with an empty line: the module
imports nothing.

  $ printf '%s\n' '' '(interface "Other.Place"' \
  >   '(type "Other.Item" () abstract))' > descriptions/Other__Place.lean-deps
  $ ./render_description.exe descriptions/Mine.lean-deps Mine \
  >   > rendered.log 2>&1
  $ grep -o -F 'val mine_second : Other__Place.other_item' rendered.log
  val mine_second : Other__Place.other_item
  $ ./render_description.exe descriptions/Mine.lean-deps Theirs \
  >   > theirs.log 2>&1
  [2]
  $ grep -o -F "descriptions/Mine.lean-deps describes the interface of the \
  > Lean module Mine, and not that of the unit Theirs" theirs.log
  descriptions/Mine.lean-deps describes the interface of the Lean module Mine, and not that of the unit Theirs
  $ sed 's/"Other.Place"/"Else.Where"/' descriptions/Other__Place.lean-deps \
  >   > descriptions/moved
  $ mv descriptions/moved descriptions/Other__Place.lean-deps
  $ ./render_description.exe descriptions/Mine.lean-deps Mine \
  >   > moved.log 2>&1
  [2]
  $ grep -o -F "descriptions/Other__Place.lean-deps describes the interface \
  > of the Lean module Else.Where, and not that of the Lean module \
  > Other.Place" moved.log
  descriptions/Other__Place.lean-deps describes the interface of the Lean module Else.Where, and not that of the Lean module Other.Place
  $ cat >> descriptions/Mine.lean-deps <<'END'
  > (interface "Mine"
  > (type "Mine.Other" () abstract))
  > END
  $ ./render_description.exe descriptions/Mine.lean-deps Mine \
  >   > second.log 2>&1
  [2]
  $ grep -o -F 'describes the interface of its unit a second time' second.log
  describes the interface of its unit a second time

The description of another unit is read whole: an item that the exporter
does not write is an error there too, and is not skipped.

  $ rm -rf descriptions
  $ mkdir descriptions
  $ printf '%s\n' '' '(interface "Mine"' \
  >   '(value "Mine.first" () (declared "Other.Place" "Other.Item")))' \
  >   > descriptions/Mine.lean-deps
  $ printf '%s\n' '' '(interface "Other.Place"' \
  >   '(type "Other.Item" () abstract)' \
  >   '(typee "Other.item" () abstract))' > descriptions/Other__Place.lean-deps
  $ ./render_description.exe descriptions/Mine.lean-deps Mine \
  >   > item.log 2>&1
  [2]
  $ grep -o -F 'Expected (type ...) or (value ...)' item.log
  Expected (type ...) or (value ...)
  $ sed 's/^(typee .*/(value "Other.v" () (var 0)))/' \
  >   descriptions/Other__Place.lean-deps > descriptions/moved
  $ mv descriptions/moved descriptions/Other__Place.lean-deps
  $ ./render_description.exe descriptions/Mine.lean-deps Mine \
  >   > variable.log 2>&1
  [2]
  $ grep -o -F 'Type variable 0 is not bound' variable.log
  Type variable 0 is not bound

A section interface without a module is a description too: it is an error
alone, and a second description beside another one.

  $ printf '%s\n' '' '(interface)' > descriptions/Empty.lean-deps
  $ ./render_description.exe descriptions/Empty.lean-deps Empty \
  >   > empty.log 2>&1
  [2]
  $ grep -o -F 'Expected (interface MODULE ...)' empty.log
  Expected (interface MODULE ...)
  $ printf '%s\n' '' '(interface "Twice" (value "good" () bool))' \
  >   '(interface)' > descriptions/Twice.lean-deps
  $ ./render_description.exe descriptions/Twice.lean-deps Twice \
  >   > twice.log 2>&1
  [2]
  $ grep -o -F 'describes the interface of its unit a second time' twice.log
  describes the interface of its unit a second time
  $ printf '%s\n' '' '(interface)' \
  >   '(interface "Twice" (value "good" () bool))' \
  >   > descriptions/Twice.lean-deps
  $ ./render_description.exe descriptions/Twice.lean-deps Twice \
  >   > twice.log 2>&1
  [2]
  $ grep -o -F 'describes the interface of its unit a second time' twice.log
  describes the interface of its unit a second time

A name is read only as the exporter writes it: a backslash before a dot or
a backslash, the mark of a component made of digits, and the anonymous
name. Another use of a backslash would make two texts one name. Two items
of one kind with the same name are an error.

  $ for text in '(interface "\\Spelt" (value "a" () bool))' \
  >   '(interface "\\#Spelt" (value "a" () bool))' \
  >   '(interface "Spelt" (value "o\\wn" () bool))' \
  >   '(interface "Spelt" (value "own\\" () bool))' \
  >   '(interface "Spelt" (value "\\#12a" () bool))'; do
  >   printf '\n%s\n' "$text" > descriptions/Spelt.lean-deps
  >   ./render_description.exe descriptions/Spelt.lean-deps Spelt \
  >     > spelt.log 2>&1
  >   echo "status $?"
  >   grep -o -F 'Expected a Lean name, as the exporter writes it' spelt.log
  > done
  status 2
  Expected a Lean name, as the exporter writes it
  status 2
  Expected a Lean name, as the exporter writes it
  status 2
  Expected a Lean name, as the exporter writes it
  status 2
  Expected a Lean name, as the exporter writes it
  status 2
  Expected a Lean name, as the exporter writes it
  $ printf '\n%s\n' '(interface "Spelt" (value "a\\.b" () bool)
  > (value "\\#12" () bool) (value "c\\\\d" () bool) (value "\\@" () bool))' \
  >   > descriptions/Spelt.lean-deps
  $ ./render_description.exe descriptions/Spelt.lean-deps Spelt \
  >   > spelt.log 2>&1
  $ grep -o -F 'val a_b : bool' spelt.log
  val a_b : bool
  $ for text in '(value "own" () bool) (value "own" () string)' \
  >   '(type "T" () abstract) (type "T" () abstract)' \
  >   '(type "T" () (variant public ("T.a") ("T.a")))' \
  >   '(type "T" () (record public ("a" bool) ("a" string)))'; do
  >   printf '\n%s\n' "(interface \"Spelt\" $text)" \
  >     > descriptions/Spelt.lean-deps
  >   ./render_description.exe descriptions/Spelt.lean-deps Spelt \
  >     > spelt.log 2>&1
  >   echo "status $?"
  >   grep -o -F 'has the name of an earlier item of the same kind' spelt.log
  > done
  status 2
  has the name of an earlier item of the same kind
  status 2
  has the name of an earlier item of the same kind
  status 2
  has the name of an earlier item of the same kind
  status 2
  has the name of an earlier item of the same kind

The modules lower and Lower have the same unit. The error for the
description of one where the other is named has both Lean names.

  $ printf '\n%s\n' '(interface "Lower" (type "T" () abstract))' \
  >   > descriptions/Lower.lean-deps
  $ printf '\n%s\n' \
  >   '(interface "Upper" (value "x" () (declared "lower" "T")))' \
  >   > descriptions/Upper.lean-deps
  $ ./render_description.exe descriptions/Upper.lean-deps Upper \
  >   > lower.log 2>&1
  [2]
  $ grep -o -F "descriptions/Lower.lean-deps describes the interface of the \
  > Lean module Lower, and not that of the Lean module lower" lower.log
  descriptions/Lower.lean-deps describes the interface of the Lean module Lower, and not that of the Lean module lower

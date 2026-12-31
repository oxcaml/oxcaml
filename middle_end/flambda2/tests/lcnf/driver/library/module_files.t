For a file under module (Lean's module system), Lean writes four more
files beside the .olean file, which are needed by any module that imports
it. These files are kept in the cache. With -lean-library, they are
outputs declared by -lean-module. The Lean directory of the first part of
the check starts as a copy of lean_seed.

  $ cp -R -L ../lean_seed _lean
  $ chmod -R u+w _lean
  $ printf '%s\n' module prelude 'public import Init.Data.Repr' \
  >   'public def square (n : Nat) : Nat := n * n + 1' > Modone.lean
  $ printf '%s\n' module prelude 'public import Modone' \
  >   'public import Init.Data.Repr' \
  >   'public def message : String := Std.Format.pretty (repr [square 3])' \
  >   > Modtwo.lean
  $ echo 'let () = Lean_program.start (); print_endline Modtwo.message' \
  >   > modmain.ml
  $ ocamlopt_lean -O3 -I _lean -c Modone.lean Modtwo.lean
  $ ocamlopt_lean -O3 -I _lean Modone.cmx Modtwo.cmx modmain.ml \
  >   -o modcache.exe
  $ ./modcache.exe
  [10]
  $ mkdir -p libmod/a libmod/b
  $ cp Modone.lean libmod/a/
  $ cp Modtwo.lean libmod/b/
  $ cp modmain.ml libmod/
  $ cd libmod
  $ ocamlopt_lean -O3 -lean-library ../small_library -c a/Modone.lean \
  >   > ../undeclared.log 2>&1
  [2]
  $ grep -o -e 'Give -lean-module' ../undeclared.log
  Give -lean-module
  $ ocamlopt_lean -O3 -lean-library ../small_library -lean-module \
  >   -c a/Modone.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -lean-module -I a \
  >   -c b/Modtwo.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -I b -c modmain.ml
  $ ocamlopt_lean -O3 -lean-library ../small_library a/Modone.cmx \
  >   b/Modtwo.cmx modmain.cmx -o ../modlib.exe
  $ find b -type f | LC_ALL=C sort
  b/Modtwo.cmi
  b/Modtwo.cmx
  b/Modtwo.ir
  b/Modtwo.ir.sig
  b/Modtwo.lcnf
  b/Modtwo.lean
  b/Modtwo.lean-deps
  b/Modtwo.lean-user
  b/Modtwo.mli
  b/Modtwo.o
  b/Modtwo.olean
  b/Modtwo.olean.private
  b/Modtwo.olean.server
  $ ../modlib.exe
  [10]
  $ printf '%s\n' prelude 'import Init.Data.Repr' 'def plain : Nat := 1' \
  >   > Plain.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -lean-module \
  >   -c Plain.lean > ../plain.log 2>&1
  [2]
  $ grep -o 'the file does not start with module' ../plain.log
  the file does not start with module

Lean writes only two of the four files for a file under module in which
the option compiler.postponeCompile is true at the end. The file is
rejected with and without -lean-module. The message names the files and
does not name -lean-module, and the files that Lean wrote for the module
are removed.

  $ printf '%s\n' module prelude 'public import Init.Data.Repr' \
  >   'public def postponed (n : Nat) : Nat := n' \
  >   'set_option compiler.postponeCompile true' > Postponed.lean
  $ for option in -lean-module -g; do
  >   ocamlopt_lean -O3 -lean-library ../small_library $option \
  >     -c Postponed.lean > ../postponed.log 2>&1
  >   echo "status $?"
  >   grep -o 'Lean wrote [^ ]* [^ ]* but not' ../postponed.log
  >   grep -o 'but not [^ ]* [^ ]*ir.sig' ../postponed.log
  >   grep -o 'check that neither the file nor an option of -leanopt sets it' \
  >     ../postponed.log
  >   grep -c -e '-lean-module' ../postponed.log
  >   ls | grep '^Postponed\.'
  > done
  status 2
  Lean wrote ./Postponed.olean.server, ./Postponed.olean.private but not
  but not ./Postponed.ir, ./Postponed.ir.sig
  check that neither the file nor an option of -leanopt sets it
  0
  Postponed.lean
  Postponed.lean-user
  status 2
  Lean wrote ./Postponed.olean.server, ./Postponed.olean.private but not
  but not ./Postponed.ir, ./Postponed.ir.sig
  check that neither the file nor an option of -leanopt sets it
  0
  Postponed.lean
  Postponed.lean-user

Lean can fail after it has written files of the module. Here it cannot
write the file that an option of -leanopt names, and it has written three
of the five files. The command removes them, with the Lean directory and
with -lean-library. Without -lean-module, a later command would otherwise
reject the two files beside the .olean file as files of the user.

  $ profile='-Dtrace.profiler.output=absent/profile.json'
  $ ocamlopt_lean -O3 -lean-library ../small_library -leanopt $profile \
  >   -c Postponed.lean > ../failed.log 2>&1
  [2]
  $ grep -c "Lean's elaboration of the module Postponed failed" ../failed.log
  1
  $ ls | grep '^Postponed\.'
  Postponed.lean
  Postponed.lean-user
  $ sed -e '/^module/d' -e 's/^public //' -e '/set_option/d' Postponed.lean \
  >   > Plain.lean
  $ mv Plain.lean Postponed.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -c Postponed.lean
  $ cd ..
  $ printf '%s\n' module prelude 'public import Init.Data.Repr' \
  >   'public def postponed (n : Nat) : Nat := n' \
  >   'set_option compiler.postponeCompile true' > Postponed.lean
  $ ocamlopt_lean -O3 -I _lean -leanopt $profile -c Postponed.lean \
  >   > failed.log 2>&1
  [2]
  $ grep -c "Lean's elaboration of the module Postponed failed" failed.log
  1
  $ ls _lean | grep -c -e '^Postponed\.olean' -e '^Postponed\.ir'
  0
  [1]

With -lean-library, anything missing or out of date is an error: a module
of Lean's libraries that is not in the library, an object file different
from the one compiled, an incomplete library, and a library given as the
directory of -lean-dir.

  $ mkdir liberr
  $ cat > liberr/Table.lean <<END
  > import Std.Data.HashMap
  > def table : Std.HashMap Nat Nat := ({} : Std.HashMap Nat Nat).insert 1 2
  > def size : Nat := table.size
  > END
  $ ocamlopt_lean -O3 -lean-library small_library -c liberr/Table.lean \
  >   > table.log 2>&1
  [2]
  $ grep -o 'which is not in the Lean library small_library' table.log
  which is not in the Lean library small_library
  $ printf 'prelude\nimport Init.Data.Repr\ndef changed : Nat := 1\n' \
  >   > liberr/Changed.lean
  $ ocamlopt_lean -O3 -lean-library small_library -c liberr/Changed.lean
  $ echo >> liberr/Changed.o
  $ ocamlopt_lean -O3 -lean-library small_library liberr/Changed.cmx \
  >   -o liberr/changed.exe > object.log 2>&1
  [2]
  $ grep -o 'are not the files produced by that compilation' object.log
  are not the files produced by that compilation

A Lean directory, which is not a library.

  $ echo 'def one : Nat := 1' > One.lean
  $ ocamlopt_lean -O3 -lean-dir _lean -c One.lean
  $ ocamlopt_lean -O3 -lean-library _lean -c liberr/Changed.lean \
  >   > incomplete.log 2>&1
  [2]
  $ grep -o 'is not a complete Lean library' incomplete.log
  is not a complete Lean library
  $ ocamlopt_lean -O3 -lean-dir small_library -c liberr/Changed.lean \
  >   > directory.log 2>&1
  [2]
  $ grep -o 'is a Lean library built by -lean-make-library' directory.log
  is a Lean library built by -lean-make-library
  $ ocamlopt_lean -O3 -lean-library small_library -lean-dir _lean \
  >   -c liberr/Changed.lean > both.log 2>&1
  [2]
  $ grep -o -e '-lean-library cannot be given with -lean-dir' both.log
  -lean-library cannot be given with -lean-dir

An output inside the library, which is never modified.

  $ ocamlopt_lean -O3 -lean-library small_library \
  >   -o small_library/Changed.cmx -c liberr/Changed.lean > inside.log 2>&1
  [2]
  $ grep -o 'would be in the Lean library' inside.log
  would be in the Lean library

An imported module that Lean compiled but ocamlopt did not, even when
its only use is optimised away.

  $ printf 'prelude\nimport Init.Data.Repr\n@[inline] def k : Nat := 42\n' \
  >   > liberr/Inline.lean
  $ printf 'prelude\nimport Inline\ndef cont : Nat := k\n' > liberr/Cont.lean
  $ "${LEAN:-lean}" -o liberr/Inline.olean liberr/Inline.lean
  $ ocamlopt_lean -O3 -lean-library small_library -I liberr \
  >   -c liberr/Cont.lean > imported.log 2>&1
  [2]
  $ grep -o 'but not by ocamlopt -c' imported.log
  but not by ocamlopt -c

A library of another version is also detected at link time.

  $ cp -R -L small_library vlib
  $ chmod -R u+w vlib
  $ echo 'lean another version' >> vlib/VERSION
  $ ocamlopt_lean -O3 -lean-library small_library -c liberr/Changed.lean
  $ ocamlopt_lean -O3 -lean-library vlib liberr/Changed.cmx \
  >   -o liberr/changed.exe > version.log 2>&1
  [2]
  $ grep -o 'was built with a version of Lean' version.log
  was built with a version of Lean

The path of -lean-library names nothing, a file that is not a directory,
or a path below such a file. The message is the same for a compilation and
for a link. It gives the error of the system for a path that cannot be
read, and does not advise making a library at the path of a file.

  $ : > afile
  $ for arguments in '-c liberr/Changed.lean' 'liberr/Changed.cmx'; do
  >   for library in absent afile afile/below; do
  >     ocamlopt_lean -O3 -lean-library $library $arguments \
  >       -o liberr/changed.exe > missing.log 2>&1
  >     echo "status $?"
  >     grep -o -e 'cannot be read ([^)]*)\. Name' \
  >       -e 'is not a directory\. Name' -e 'If no library exists there' \
  >       -e 'a library that -lean-make-library made' missing.log
  >   done
  > done
  status 2
  cannot be read (absent: No such file or directory). Name
  If no library exists there
  status 2
  is not a directory. Name
  a library that -lean-make-library made
  status 2
  cannot be read (afile/below: Not a directory). Name
  If no library exists there
  status 2
  cannot be read (absent: No such file or directory). Name
  If no library exists there
  status 2
  is not a directory. Name
  a library that -lean-make-library made
  status 2
  cannot be read (afile/below: Not a directory). Name
  If no library exists there

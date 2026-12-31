With -lean-library, no file written by a command may be in the library.
This includes the .olean file of the module, which is written below the
directory of the output. The library of the check is a copy of
small_library, since the check creates links to its files and a directory
in it.

  $ cp -R -L small_library checks_lean_library
  $ chmod -R u+w checks_lean_library
  $ mkdir -p libout/checks_lean_library
  $ printf 'prelude\nimport Init.Data.Repr\ndef x : Nat := 1\n' \
  >   > libout/checks_lean_library/Inlib.lean
  $ find checks_lean_library -type f | LC_ALL=C sort > libout.before
  $ ocamlopt_lean -O3 -lean-library checks_lean_library -lean-root libout \
  >   -o Checks_lean_library__Inlib.cmx \
  >   -c libout/checks_lean_library/Inlib.lean > inlib.log 2>&1
  [2]
  $ grep -o -F 'checks_lean_library/Inlib.olean would be in the Lean library' \
  >   inlib.log
  checks_lean_library/Inlib.olean would be in the Lean library

The same holds through a symbolic link to the library.

  $ mkdir -p libout/input/Srcpkg
  $ ln -s ../checks_lean_library libout/Srcpkg
  $ printf 'prelude\nimport Init.Data.Repr\ndef y : Nat := 1\n' \
  >   > libout/input/Srcpkg/Inlink.lean
  $ (cd libout && ocamlopt_lean -O3 -lean-library ../checks_lean_library \
  >   -lean-root input -o Srcpkg__Inlink.cmx -c input/Srcpkg/Inlink.lean) \
  >   > inlink.log 2>&1
  [2]
  $ grep -o -F 'Srcpkg/Inlink.olean would be in the Lean library' inlink.log
  Srcpkg/Inlink.olean would be in the Lean library

The same holds for an output that is a symbolic link to a file of the
library.

  $ cp checks_lean_library/Init__Data__Repr.lean-deps libout.lean-deps
  $ ln -s ../checks_lean_library/Init__Data__Repr.lean-deps \
  >   libout/Leaf.lean-deps
  $ printf 'prelude\nimport Init.Data.Repr\ndef z : Nat := 1\n' \
  >   > libout/Leaf.lean
  $ ocamlopt_lean -O3 -lean-library checks_lean_library -c libout/Leaf.lean \
  >   > leaf.log 2>&1
  [2]
  $ grep -o -F 'Leaf.lean-deps would be in the Lean library' leaf.log
  Leaf.lean-deps would be in the Lean library

An output that is a hard link to a file of the library is replaced instead
of being written through. With -S, the assembly file is also an output. An
output path that contains .. is rejected, because a link before the ..
could lead into the library.

  $ ln checks_lean_library/Init__Data__Repr.lean-deps libout/Hard.lean-deps
  $ printf 'prelude\nimport Init.Data.Repr\ndef h : Nat := 1\n' \
  >   > libout/Hard.lean
  $ ocamlopt_lean -O3 -lean-library checks_lean_library -c libout/Hard.lean
  $ ln -s ../checks_lean_library/Init__Data__Repr.lean-deps libout/Asm.s
  $ cp libout/Hard.lean libout/Asm.lean
  $ ocamlopt_lean -O3 -lean-library checks_lean_library -S -c libout/Asm.lean \
  >   > asm.log 2>&1
  [2]
  $ grep -o -F 'Asm.s would be in the Lean library' asm.log
  Asm.s would be in the Lean library
  $ ocamlopt_lean -O3 -lean-library checks_lean_library \
  >   -o libout/../Hard.cmx -c libout/Hard.lean > dotdot.log 2>&1
  [2]
  $ grep -o -F 'has a .. component' dotdot.log
  has a .. component
  $ ocamlopt_lean -O3 -lean-library checks_lean_library libout/Hard.cmx \
  >   -o checks_lean_library/prog > prog.log 2>&1
  [2]
  $ grep -o 'checks_lean_library/prog would be in the Lean library' prog.log
  checks_lean_library/prog would be in the Lean library

The same holds for a link that does not read the library: its Lean code is
in an archive, and it is given the archive of the library.

  $ ocamlopt_lean -a libout/Hard.cmx -o libout/hard.cmxa
  $ ocamlopt_lean -O3 -lean-library checks_lean_library unix.cmxa \
  >   lean_runtime.cmxa checks_lean_library/lean_lib.cmxa libout/hard.cmxa \
  >   -o checks_lean_library/prog > archive.log 2>&1
  [2]
  $ grep -o 'checks_lean_library/prog would be in the Lean library' \
  >   archive.log
  checks_lean_library/prog would be in the Lean library

The same holds through a link followed by .., which is resolved
physically.

  $ mkdir -p checks_lean_library/sub
  $ ln -s ../checks_lean_library/sub libout/via
  $ ocamlopt_lean -O3 -lean-library checks_lean_library libout/Hard.cmx \
  >   -o libout/via/../prog > via.log 2>&1
  [2]
  $ grep -o 'would be in the Lean library' via.log
  would be in the Lean library
  $ rmdir checks_lean_library/sub

The .cmti file is an output only with -bin-annot. The .cmt file is never
one: the command does not write it, and leaves it untouched.

  $ echo kept > libout/Hard.cmt
  $ ocamlopt_lean -O3 -lean-library checks_lean_library -c libout/Hard.lean
  $ ocamlopt_lean -O3 -lean-library checks_lean_library -bin-annot \
  >   -c libout/Hard.lean
  $ cat libout/Hard.cmt
  kept
  $ test -f libout/Hard.cmti
  $ cmp libout.lean-deps checks_lean_library/Init__Data__Repr.lean-deps
  $ find checks_lean_library -type f | LC_ALL=C sort > libout.after
  $ cmp libout.before libout.after

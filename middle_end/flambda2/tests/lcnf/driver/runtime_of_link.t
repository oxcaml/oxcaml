A unit that the driver compiled from Lean is known by a field of its .cmx
file, whatever the link is given and whatever runtime it finds. Its record
is required, and it is linked with the runtime that it was compiled with. A
runtime that the command gives under another name is that runtime, although
a searched directory has another archive with the name of the runtime's.
Without the given runtime, the driver would add that archive, and the link
fails: the archive is not a Lean runtime, or is an archive of a project that
has a module named Lean_from_lcnf. The link also fails if the compiler's
installation has no Lean runtime, also for a unit whose record is missing as
well. A unit compiled from Lean is never linked as an OxCaml unit, without
its main.

The commands that give the directories of the unix library and of the
runtime themselves run the compiler as an installed one (see
library/installed_compiler.sh), whose standard library has both.

  $ . ./library/installed_compiler.sh
  $ where=$(ocamlopt -where)
  $ rm -rf rtlink
  $ mkdir -p rtlink/unused
  $ echo 'def main : IO Unit := IO.println "started"' > Rtlink.lean
  $ ocamlopt_lean -O3 -I _lean -c Rtlink.lean
  $ cp "$where/lean_runtime/lean_runtime.cmxa" rtlink/renamed.cmxa
  $ cp "$where/lean_runtime/lean_runtime.a" rtlink/renamed.a
  $ (cd rtlink/unused && ocamlopt -a -o lean_runtime.cmxa)
  $ search="-I rtlink/unused -I +unix -I +lean_runtime -O3 -I _lean"
  $ search="-experimental-lean $search"
  $ ocamlopt $search unix.cmxa rtlink/renamed.cmxa _lean/lean_lib.cmxa \
  >   Rtlink.cmx -o rtlink.exe
  $ ./rtlink.exe
  started
  $ ocamlopt $search unix.cmxa _lean/lean_lib.cmxa Rtlink.cmx -o rtlink.exe \
  >   > unused.log 2>&1
  [2]
  $ grep -o -F 'Lean runtime than rtlink/unused/lean_runtime.cmxa, which' \
  >   unused.log
  Lean runtime than rtlink/unused/lean_runtime.cmxa, which
  $ mkdir -p rtlink/shadow rtlink/lib
  $ echo 'let x = 99' > rtlink/shadow/lean_from_lcnf.ml
  $ (cd rtlink/shadow && ocamlopt -c lean_from_lcnf.ml)
  $ (cd rtlink/shadow && ocamlopt -a lean_from_lcnf.cmx -o lean_runtime.cmxa)
  $ ocamlopt -experimental-lean -I rtlink/shadow -I +unix \
  >   -I +lean_runtime -O3 -I _lean Rtlink.cmx -o rtlink.exe > shadow.log 2>&1
  [2]
  $ grep -o -F 'Lean runtime than rtlink/shadow/lean_runtime.cmxa, which' \
  >   shadow.log
  Lean runtime than rtlink/shadow/lean_runtime.cmxa, which
  $ for entry in "$where"/*; do
  >   if [ "$(basename "$entry")" != lean_runtime ]; then
  >     ln -s "$entry" rtlink/lib/
  >   fi
  > done
  $ OCAMLLIB="$PWD/rtlink/lib" ocamlopt -I +unix -I +lean_runtime -O3 \
  >   -experimental-lean -I _lean Rtlink.cmx -o rtlink.exe > absent.log 2>&1
  [2]
  $ grep -o -F 'the link has no Lean runtime' absent.log
  the link has no Lean runtime

The files of the unit without its record, which is in the Lean directory,
linked where there is no Lean runtime either.

  $ mkdir -p rtlink/moved
  $ cp Rtlink.cmx Rtlink.cmi Rtlink.o rtlink/moved
  $ (lib="$PWD/rtlink/lib" && cd rtlink/moved && OCAMLLIB="$lib" ocamlopt \
  >   -experimental-lean -I +unix -I +lean_runtime Rtlink.cmx \
  >   -o moved.exe) > moved.log 2>&1
  [2]
  $ grep -o -F 'Rtlink.lean-user, the record of how it was compiled, is' \
  >   moved.log
  Rtlink.lean-user, the record of how it was compiled, is

The same with the runtime given under another name. The record is required.

  $ (lib="$PWD/rtlink/lib" && cd rtlink/moved && OCAMLLIB="$lib" ocamlopt \
  >   -experimental-lean -I +unix -I +lean_runtime unix.cmxa \
  >   ../renamed.cmxa Rtlink.cmx -o moved.exe) > renamed.log 2>&1
  [2]
  $ grep -o -F 'Rtlink.lean-user, the record of how it was compiled, is' \
  >   renamed.log
  Rtlink.lean-user, the record of how it was compiled, is

The same with a part of the runtime given: the file of its unit
Lean_from_lcnf, or an archive of that unit.

  $ mkdir -p rtlink/part
  $ cp "$where/lean_runtime/lean_from_lcnf.cmx" rtlink/part
  $ (cd rtlink/part \
  >   && ar x "$where/lean_runtime/lean_runtime.a" lean_from_lcnf.o)
  $ (cd rtlink/part && ocamlopt -a lean_from_lcnf.cmx -o part.cmxa)
  $ for entry in ../part/lean_from_lcnf.cmx ../part/part.cmxa; do
  >   (lib="$PWD/rtlink/lib" && cd rtlink/moved && OCAMLLIB="$lib" ocamlopt \
  >     -experimental-lean -I +unix -I +lean_runtime "$entry" Rtlink.cmx \
  >     -o moved.exe) > part.log 2>&1
  >   echo "exit $?"
  >   grep -o -F 'Rtlink.lean-user, the record of how it was compiled, is' \
  >     part.log
  > done
  exit 2
  Rtlink.lean-user, the record of how it was compiled, is
  exit 2
  Rtlink.lean-user, the record of how it was compiled, is

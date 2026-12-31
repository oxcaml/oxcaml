A link without any unit compiled from Lean does not need -experimental-lean
and does not depend on the Lean runtime. It succeeds when the installed runtime lacks its interfaces. It
looks up its files as the linker alone does: a library that is found by
the automatic inclusion of its directory gives one alert, and a hidden
manifest that no file is looked up in is not read, also when an archive
has a unit of a project named Lean_from_lcnf. A client of such a unit is
an OxCaml unit, also when the archive has a unit named Lean_runtime. A
hidden manifest that the lookup of an archive reaches and that cannot be
read is an error, as it is for the linker. No record is looked for, also
for a unit that imports a module named Lean_from_lcnf. Such a module of a
project can be an interface without an implementation.

The standard library of the two commands is that of the compiler, with a
directory lean_runtime that contains only the archive of the runtime.
ocamlopt.opt is the compiler that ocamlopt_lean runs.

  $ where=$(ocamlopt.opt -where)
  $ mkdir -p ordinary/lib/lean_runtime
  $ for entry in "$where"/*; do
  >   if [ "$(basename "$entry")" != lean_runtime ]; then
  >     ln -s "$entry" ordinary/lib/
  >   fi
  > done
  $ cp ../../../../../lean/runtime/lean_runtime.cmxa ordinary/lib/lean_runtime
  $ echo 'let v = 41' > ordinary/first.ml
  $ echo 'let () = print_int (First.v + 1)' > ordinary/second.ml
  $ cd ordinary
  $ OCAMLLIB="$PWD/lib" ocamlopt.opt -c first.ml second.ml
  $ OCAMLLIB="$PWD/lib" ocamlopt.opt first.cmx second.cmx -o plain.exe
  $ ./plain.exe
  42

The other commands run the compiler as an installed one (see
library/installed_compiler.sh), whose standard library has the unix
library and the whole Lean runtime.

  $ cd ..
  $ . ./library/installed_compiler.sh
  $ cd ordinary
  $ ocamlopt unix.cmxa first.cmx second.cmx -o alert.exe > alerts.log 2>&1
  $ grep -c ocaml_deprecated_auto_include alerts.log
  1
  $ echo 'let x = 42' > lean_from_lcnf.ml
  $ echo 'let () = print_int Lean_from_lcnf.x' > other.ml
  $ export MANIFEST_FILES_ROOT=.
  $ ocamlopt -c lean_from_lcnf.ml other.ml
  $ ocamlopt -a lean_from_lcnf.cmx other.cmx -o project.cmxa
  $ ocamlopt -H-manifest absent project.cmxa first.cmx second.cmx \
  >   -o hidden.exe
  $ ./hidden.exe
  42

No record is looked for beside an OxCaml unit. Here the name of the record
is that of a directory, and a lookup of the record of a unit that a
manifest lists would reach a hidden manifest that does not exist.

  $ mkdir -p second.lean-user other.lean-user store
  $ cp first.cmx store/1
  $ cp first.o store/2
  $ printf '%s\n' 'f first.cmx store/1' 'f first.o store/2' > units.manifest
  $ ocamlopt -nocwd -I-manifest units.manifest -H-manifest absent.manifest \
  >   first.cmx ./second.cmx -o records.exe
  $ ./records.exe
  42

A hidden manifest that cannot be read is reported when the lookup of an
archive reaches it, whether or not another manifest lists the archive.

  $ echo 'f inlib.cmxa first.cmxa' > lib.manifest
  $ ocamlopt -a first.cmx -o first.cmxa
  $ ocamlopt -H-manifest absent.manifest -H-manifest lib.manifest \
  >   inlib.cmxa second.cmx -o listed.exe > listed.log 2>&1
  [2]
  $ grep -o 'absent.manifest: No such file or directory' listed.log
  absent.manifest: No such file or directory
  $ ocamlopt -H-manifest absent.manifest nothere.cmxa second.cmx \
  >   -o nothere.exe > nothere.log 2>&1
  [2]
  $ grep -o 'absent.manifest: No such file or directory' nothere.log
  absent.manifest: No such file or directory

An archive of a project with units named as those of the Lean runtime.

  $ echo 'let unused = 0' > lean_runtime.ml
  $ echo 'let start () = ()' > lean_program.ml
  $ ocamlopt -c lean_runtime.ml lean_program.ml
  $ ocamlopt -a lean_from_lcnf.cmx lean_runtime.cmx lean_program.cmx \
  >   -o named.cmxa
  $ ocamlopt ./named.cmxa other.cmx -o named.exe
  $ ./named.exe
  42

An interface named Lean_from_lcnf without an implementation, with its
client given as a file and in an archive.

  $ mkdir -p typeonly
  $ echo 'type t = int' > typeonly/lean_from_lcnf.mli
  $ echo 'let answer : Lean_from_lcnf.t = 42' > typeonly/answer.ml
  $ echo 'let () = print_int Answer.answer' > typeonly/main.ml
  $ cd typeonly
  $ ocamlopt -c lean_from_lcnf.mli answer.ml main.ml
  $ ocamlopt answer.cmx main.cmx -o files.exe
  $ ./files.exe
  42
  $ ocamlopt -a answer.cmx -o project.cmxa
  $ ocamlopt project.cmxa main.cmx -o archive.exe
  $ ./archive.exe
  42

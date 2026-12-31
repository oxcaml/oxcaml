Units that import Lean_from_lcnf but were not compiled from Lean are linked
like other units. The check covers a unit of a project that has its own
Lean_from_lcnf. A pack of a unit compiled from Lean links with and without
the libraries given explicitly.

  $ mkdir -p lookalike/project lookalike/lower lookalike/bundle
  $ cd lookalike
  $ echo 'let value = 23' > project/Lean_from_lcnf.ml
  $ echo 'let () = print_int Lean_from_lcnf.value' > project/Client.ml
  $ (cd project && ocamlopt_lean -O3 Lean_from_lcnf.ml Client.ml -o ordinary)
  $ project/ordinary && echo
  23
  $ (cd project \
  >   && ocamlopt_lean -O3 -opaque Lean_from_lcnf.ml Client.ml -o opaque)
  $ project/opaque && echo
  23
  $ echo 'let value = 23' > lower/lean_from_lcnf.ml
  $ echo 'let () = print_int Lean_from_lcnf.value' > lower/client.ml
  $ (cd lower && ocamlopt_lean -O3 lean_from_lcnf.ml client.ml -o lower)
  $ lower/lower && echo
  23
  $ printf 'prelude\nimport Init.Data.Repr\ndef hello : Nat := 42\n' > N.lean
  $ sed 's/hello/other/' N.lean > Q.lean
  $ echo 'let () = print_endline (Lean_types.Nat.to_string P.N.hello)' \
  >   > client.ml
  $ ocamlopt_lean -O3 -lean-library ../small_library -for-pack P -c N.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -I ../small_library \
  >   -pack N.cmx -o P.cmx
  $ ocamlopt_lean -O3 -lean-library ../small_library -I ../small_library \
  >   unix.cmxa lean_runtime.cmxa ../small_library/lean_lib.cmxa P.cmx \
  >   client.ml -o packed
  $ ./packed
  42
  $ ocamlopt_lean -O3 -lean-library ../small_library -I ../small_library \
  >   P.cmx client.ml -o packed_alone
  $ ./packed_alone
  42
  $ ocamlopt_lean -a P.cmx -o p.cmxa
  $ ocamlopt_lean -O3 -lean-library ../small_library -I ../small_library \
  >   p.cmxa client.ml -o packed_archive
  $ ./packed_archive
  42

A pack can have the name of a module of Lean's libraries. The archive of
these libraries is still added.

  $ mkdir reserved
  $ ocamlopt_lean -O3 -lean-library ../small_library -for-pack Std \
  >   -o reserved/N.cmx -c N.lean
  $ (cd reserved && ocamlopt_lean -O3 -lean-library ../../small_library \
  >   -I ../../small_library -pack N.cmx -o Std.cmx)
  $ sed 's/P\.N/Std.N/' client.ml > reserved/client.ml
  $ ocamlopt_lean -a reserved/Std.cmx -o reserved/std.cmxa
  $ for file in Std.cmx std.cmxa; do
  >   ocamlopt_lean -O3 -lean-library ../small_library -I reserved \
  >     -I ../small_library reserved/$file reserved/client.ml \
  >     -o reserved/client && reserved/client
  > done
  42
  42

The .cmx file of a unit compiled from Lean says so, and so do that of a pack
of the unit and an archive that contains the unit. That of an OxCaml unit
does not. ocamlobjinfo.opt is the ocamlobjinfo of the build.

  $ ocamlopt_lean -O3 -lean-library ../small_library -c Q.lean
  $ ocamlopt_lean -a Q.cmx client.cmx -o mixed.cmxa
  $ for file in N.cmx Q.cmx mixed.cmxa P.cmx p.cmxa client.cmx project/Client.cmx \
  >   project/Lean_from_lcnf.cmx
  > do
  >   echo "$file: $(ocamlobjinfo.opt $file | grep -c '^Compiled from Lean')"
  > done
  N.cmx: 1
  Q.cmx: 1
  mixed.cmxa: 1
  P.cmx: 1
  p.cmxa: 1
  client.cmx: 0
  project/Client.cmx: 0
  project/Lean_from_lcnf.cmx: 0

A unit compiled from Lean is recognised as such, including under -opaque
and when a module with the name of the marker comes first in the search
path.

  $ printf 'prelude\nimport Init.Data.Repr\ndef x : Nat := 1\n' > Opq.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -opaque -c Opq.lean
  $ rm Opq.lean-user

A Lean file is not compiled against a project's Lean_from_lcnf, which
would make its unit appear to be an OxCaml unit. The directory of the
project must come before that of the Lean runtime in the search path, so
the compiler is run as an installed one (see installed_compiler.sh).

  $ . ../installed_compiler.sh
  $ ocamlopt -I project -I +unix -I +lean_runtime -O3 -lean "${LEAN:-lean}" \
  >   -experimental-lean -lean-library ../small_library -c Opq.lean > ../project.log 2>&1
  [2]
  $ grep -o 'Lean_from_lcnf is a module of the Lean runtime' ../project.log
  Lean_from_lcnf is a module of the Lean runtime
  $ ocamlopt_lean -O3 -lean-library ../small_library -opaque -c Opq.lean
  $ rm Opq.lean-user

The unit is known by its .cmx file, whatever archive of the runtime the link
finds. Here the archive is without the interfaces of the runtime.

  $ cp "$(ocamlopt -where)/lean_runtime/lean_runtime.cmxa" bundle
  $ ocamlopt -I bundle -I +unix -I +lean_runtime -O3 -lean "${LEAN:-lean}" \
  >   -experimental-lean -lean-library ../small_library Opq.cmx -o reloc.exe \
  >   > ../bundle.log 2>&1
  [2]
  $ grep -o -F \
  >   'Opq.lean-user, the record of how it was compiled, is missing' \
  >   ../bundle.log
  Opq.lean-user, the record of how it was compiled, is missing
  $ ocamlopt_lean -O3 -lean-library ../small_library -I project Opq.cmx \
  >   -o opq.exe > ../opq.log 2>&1
  [2]
  $ grep -o -F \
  >   'Opq.lean-user, the record of how it was compiled, is missing' \
  >   ../opq.log
  Opq.lean-user, the record of how it was compiled, is missing

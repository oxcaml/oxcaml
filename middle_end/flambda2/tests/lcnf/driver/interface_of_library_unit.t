OxCaml takes the types of a unit of Lean's libraries from the .cmi file
that its search path gives for the unit. A compilation fails if that file
is neither the file of the Lean directory nor a copy of it. Here a project
has an OxCaml unit with the name of a unit of Lean's libraries. Its type
has the constructors of Except in the other order, and only its .cmi file
is in a directory that -I names. A client of a unit compiled against that
file would take ok for error. A link that includes the archive of the Lean
directory rejects such a unit. A link of an archive of the user alone does
not include that archive, and used to accept it.

  $ mkdir project copy obj away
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
  > END
  $ ocamlopt_lean -O3 -I project -c -o obj/Uses.cmx Uses.lean \
  >   > uses.log 2>&1
  [2]
  $ grep -o "needs the unit Init__Prelude of Lean's libraries" uses.log
  needs the unit Init__Prelude of Lean's libraries
  $ grep -o 'project/Init__Prelude.cmi, which OxCaml finds' uses.log
  project/Init__Prelude.cmi, which OxCaml finds
  $ grep -o 'is neither _lean/Init__Prelude.cmi nor a copy of it' uses.log
  is neither _lean/Init__Prelude.cmi nor a copy of it

The current directory is searched first, unless -nocwd is given.

  $ cp project/Init__Prelude.cmi .
  $ ocamlopt_lean -O3 -c -o obj/Uses.cmx Uses.lean > uses.log 2>&1
  [2]
  $ grep -o 'and Init__Prelude.cmi, which OxCaml finds' uses.log
  and Init__Prelude.cmi, which OxCaml finds
  $ grep -o 'The current directory is searched unless -nocwd is given' \
  >   uses.log
  The current directory is searched unless -nocwd is given
  $ ocamlopt_lean -O3 -nocwd -c -o obj/Uses.cmx Uses.lean
  $ rm Init__Prelude.cmi

A copy of the file of the Lean directory is that file.

  $ cp _lean/Init__Prelude.cmi copy
  $ ocamlopt_lean -O3 -I copy -c -o obj/Uses.cmx Uses.lean

A build can keep, in a directory that -I names, a symbolic link to the
file of the Lean directory. The link has no target until the unit is
compiled for the first time, and has none again once the file is removed.
The compilation accepts such a link, and compiles the unit.

  $ mkdir links
  $ ln -s ../_lean/Init__Data__Queue.cmi links/Init__Data__Queue.cmi
  $ test -e links/Init__Data__Queue.cmi
  [1]
  $ cat > Waits.lean <<END
  > prelude
  > import Init.Data.Queue
  > def waiting : Std.Queue Nat := .empty
  > END
  $ ocamlopt_lean -O3 -I links -c -o obj/Waits.cmx Waits.lean
  $ test -e links/Init__Data__Queue.cmi
  $ rm _lean/Init__Data__Queue.cmi
  $ ocamlopt_lean -O3 -I links -c -o obj/Waits.cmx Waits.lean
  $ test -e links/Init__Data__Queue.cmi

A link without a target that leads to another directory is rejected.

  $ rm _lean/Init__Data__Queue.cmi
  $ ln -sf ../project/Init__Data__Queue.cmi links/Init__Data__Queue.cmi
  $ ocamlopt_lean -O3 -I links -c -o obj/Waits.cmx Waits.lean \
  >   > waits.log 2>&1
  [2]
  $ grep -o 'and links/Init__Data__Queue.cmi, which OxCaml finds' waits.log
  and links/Init__Data__Queue.cmi, which OxCaml finds

The unit is compiled against the interface of the Lean directory, so OxCaml
rejects a client that is compiled against the other one. The client that
is compiled against the same interface, linked with an archive of the user
alone from a directory that has no Lean directory, prints what a Lean
program prints.

  $ cat > client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   match Uses.result with
  >   | Init__Prelude.Ok text -> print_endline ("ok: " ^ text)
  >   | Init__Prelude.Error text -> print_endline ("error: " ^ text)
  > END
  $ ocamlopt_lean -O3 -I project -I obj -c client.ml > client.log 2>&1
  [2]
  $ grep -o 'inconsistent assumptions over interface Init__Prelude' \
  >   client.log
  inconsistent assumptions over interface Init__Prelude
  $ ocamlopt_lean -O3 -I obj -I _lean -c client.ml
  $ ocamlopt_lean -O3 -a obj/Uses.cmx -o uses.cmxa
  $ cd away
  $ ocamlopt_lean -O3 ../uses.cmxa ../client.cmx -o archive.exe
  $ ./archive.exe
  ok: cake

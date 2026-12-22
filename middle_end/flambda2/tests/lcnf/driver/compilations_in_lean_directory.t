With the Lean directory too, the record of a unit identifies its
compilation and the compilations that the unit needs. A unit depends on
what Lean reads of the modules that its module imports, such as the
positions of the fields of a structure, and the .cmi and .cmx files of the
imported unit need not change when that changes. Here two fields of a
structure change places, under -opaque, and the two compilations of the
module have the same .cmx file, so that the check of OxCaml itself accepts
the link. The link rejects the importer until it is compiled again, and so
does the compilation of a module that imports both. A file of a needed unit
in the Lean directory that is not the file that the compilation of the unit
wrote is an error: here the .lean-deps file of an earlier compilation, from
which the driver would render the type of the importer's value under
another name.

  $ cat > Fielddetails.lean <<END
  > prelude
  > import Init.Prelude
  > structure Detail where
  >   given : String
  >   family : String
  >   valid : True
  > @[noinline] def detail (x y : String) : Detail := ⟨x, y, True.intro⟩
  > END
  $ cat > Fieldview.lean <<END
  > prelude
  > import Fielddetails
  > def getGiven (d : Detail) : String := d.given
  > def showGiven (x y : String) : String := (detail x y).given
  > END
  $ cat > field_client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline
  >     (Fieldview.get_given (Fielddetails.detail "Ada" "Lovelace"));
  >   print_endline (Fieldview.show_given "Ada" "Lovelace")
  > END
  $ ocamlopt_lean -O3 -I _lean -c -opaque Fielddetails.lean
  $ ocamlopt_lean -O3 -I _lean -c -opaque Fieldview.lean
  $ ocamlopt_lean -O3 -I _lean -opaque Fielddetails.cmx Fieldview.cmx \
  >   field_client.ml -o fields.exe
  $ ./fields.exe
  Ada
  Ada
  $ cp Fielddetails.cmx Fielddetails.first.cmx
  $ cat > Fielddetails.lean <<END
  > prelude
  > import Init.Prelude
  > structure Detail where
  >   family : String
  >   given : String
  >   valid : True
  > @[noinline] def detail (x y : String) : Detail := ⟨y, x, True.intro⟩
  > END
  $ ocamlopt_lean -O3 -I _lean -c -opaque Fielddetails.lean
  $ cmp Fielddetails.first.cmx Fielddetails.cmx
  $ ocamlopt_lean -O3 -I _lean -opaque Fielddetails.cmx Fieldview.cmx \
  >   field_client.cmx -o fields.exe > fields.log 2>&1
  [2]
  $ grep -o -F \
  >   'another compilation of the Lean module of unit Fielddetails' \
  >   fields.log
  another compilation of the Lean module of unit Fielddetails
  $ printf '%s\n' prelude 'import Fieldview' 'import Fielddetails' \
  >   'def both (x y : String) : String := showGiven x y' > Fieldboth.lean
  $ ocamlopt_lean -O3 -I _lean -opaque -c Fieldboth.lean > fieldboth.log 2>&1
  [2]
  $ grep -o -F \
  >   'the Lean unit Fieldview was compiled against another' \
  >   fieldboth.log
  the Lean unit Fieldview was compiled against another
  $ ocamlopt_lean -O3 -I _lean -c -opaque Fieldview.lean
  $ ocamlopt_lean -O3 -I _lean -c -opaque Fieldboth.lean
  $ ocamlopt_lean -O3 -I _lean -opaque Fielddetails.cmx Fieldview.cmx \
  >   field_client.ml -o fields.exe
  $ ./fields.exe
  Ada
  Ada
  $ printf '%s\n' prelude 'import Init.Prelude' 'structure Person where' \
  >   '  given : String' '  family : String' > Fieldcards.lean
  $ ocamlopt_lean -O3 -I _lean -c Fieldcards.lean
  $ cp _lean/Fieldcards.lean-deps Fieldcards.first.lean-deps
  $ printf '%s\n' 'structure person where' '  family : String' \
  >   '  given : String' >> Fieldcards.lean
  $ ocamlopt_lean -O3 -I _lean -c Fieldcards.lean
  $ cp _lean/Fieldcards.lean-deps Fieldcards.second.lean-deps
  $ printf '%s\n' prelude 'import Fieldcards' \
  >   'def sample : Person := ⟨"Ada", "Lovelace"⟩' > Fielduse.lean
  $ cp Fieldcards.first.lean-deps _lean/Fieldcards.lean-deps
  $ ocamlopt_lean -O3 -I _lean -c Fielduse.lean > fielduse.log 2>&1
  [2]
  $ grep -o -F \
  >   'Fieldcards.lean-deps, a file of the Lean unit Fieldcards, is' \
  >   fielduse.log
  Fieldcards.lean-deps, a file of the Lean unit Fieldcards, is
  $ cp Fieldcards.second.lean-deps _lean/Fieldcards.lean-deps
  $ ocamlopt_lean -O3 -I _lean -c Fielduse.lean
  $ echo 'let () = print_endline Fielduse.sample.given' > field_use_client.ml
  $ ocamlopt_lean -O3 -I _lean Fieldcards.cmx Fielduse.cmx field_use_client.ml \
  >   -o fielduse.exe
  $ ./fielduse.exe
  Ada

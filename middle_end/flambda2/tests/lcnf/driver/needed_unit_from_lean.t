A unit compiled from Lean reads the values of a unit that it needs as Lean
lays them out, and the generated interface of that unit can make their
type abstract. An OxCaml unit with the same interface could give the type
another layout, so it must not take the place of the needed unit. Here
Signview reads the first field of a structure of Signdetails, and an
OxCaml module Signdetails with the generated interface has the fields in
the other order. The client is compiled against that module, so the checks
of OxCaml accept the link. The link is rejected: the unit that a unit
compiled from Lean needs must have been compiled from Lean.

  $ cat > Signdetails.lean <<END
  > prelude
  > import Init.Prelude
  > structure Detail where
  >   given : String
  >   family : String
  >   valid : True
  > @[noinline] def detail (x y : String) : Detail := ⟨x, y, True.intro⟩
  > END
  $ printf '%s\n' prelude 'import Signdetails' \
  >   'def getGiven (d : Detail) : String := d.given' > Signview.lean
  $ cat > sign_client.ml <<END
  > let () =
  >   print_endline
  >     (Signview.get_given (Signdetails.detail "Ada" "Lovelace"))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Signdetails.lean
  $ ocamlopt_lean -O3 -I _lean -c Signview.lean
  $ ocamlopt_lean -O3 -I _lean Signdetails.cmx Signview.cmx sign_client.ml \
  >   -o sign.exe
  $ ./sign.exe
  Ada
  $ mkdir mock
  $ cp _lean/Signdetails.mli Signdetails.cmi sign_client.ml mock
  $ cat > mock/Signdetails.ml <<END
  > type detail = { family : string; given : string }
  > let detail given family = { given; family }
  > END
  $ cd mock
  $ ocamlopt_lean -O3 -c Signdetails.ml
  $ cmp Signdetails.cmi ../Signdetails.cmi
  $ ocamlopt_lean -O3 -lean-dir ../_lean -I ../_lean -I .. Signdetails.cmx \
  >   ../Signview.cmx sign_client.ml -o mock.exe > mock.log 2>&1
  [2]
  $ grep -o -F 'Cannot link Signdetails.cmx with ../Signview.cmx' mock.log
  Cannot link Signdetails.cmx with ../Signview.cmx
  $ grep -o -F 'defines that unit but was not compiled from Lean' mock.log
  defines that unit but was not compiled from Lean

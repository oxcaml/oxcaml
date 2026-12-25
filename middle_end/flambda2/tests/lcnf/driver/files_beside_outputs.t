Compiling a Lean module neither replaces nor removes a file that is beside
its outputs and is not one of them, and leaves no other file there.

  $ mkdir beside
  $ echo 'def beside : Nat := 1' > beside/Beside.lean
  $ echo kept > beside/Beside.cmx.tmp
  $ ocamlopt_lean -O3 -I _lean -c beside/Beside.lean
  $ cat beside/Beside.cmx.tmp
  kept
  $ LC_ALL=C ls beside
  Beside.cmi
  Beside.cmx
  Beside.cmx.tmp
  Beside.lean
  Beside.o

The options that change how the OxCaml files of a command are read do not
apply to the interface that is generated for a Lean module, nor to the
entry point that is generated for its main. Warnings about these files
are not reported. -unboxed-types does not apply either: a type that the
interface declares with one constructor that has one field is a block. Nor
does -keywords: a name of the interface is not a keyword there.

The language extensions of a command are those of all its files. A
generated interface needs layouts for a type with a field that is stored
unboxed, and small_numbers for float32 and float32_u. A command that
disables one of the two is rejected before Lean runs, with an error that
names the extension and what needs it. The interface would otherwise fail
to compile.

  $ echo 'def main : IO Unit := IO.println "generated"' > Genmain.lean
  $ ocamlopt_lean -O3 -I _lean -w +a -warn-error +a Genmain.lean -o genmain.exe
  $ ./genmain.exe
  generated
  $ ocamlopt_lean -O3 -I _lean -nopervasives -c Genmain.lean
  $ ocamlopt_lean -O3 -I _lean -keywords 5.3+main -c Genmain.lean
  $ printf '%s\n' 'inductive Genswitch where | off | on (lit : Bool)' \
  >   'def genTwice (x : Float32) : Float32 := x + x' > Genext.lean
  $ ocamlopt_lean -O3 -I _lean -c Genext.lean
  $ rm Genext.cmi Genext.cmx Genext.o
  $ ocamlopt_lean -O3 -I _lean -no-extension layouts -c Genext.lean \
  >   > layouts.log 2>&1
  [2]
  $ grep -o -F "can have a type with a field that is stored unboxed, for \
  > which OxCaml requires the language extension layouts" layouts.log
  can have a type with a field that is stored unboxed, for which OxCaml requires the language extension layouts
  $ ocamlopt_lean -O3 -I _lean -no-extension small_numbers -c Genext.lean \
  >   > small_numbers.log 2>&1
  [2]
  $ grep -o -F "can have the types float32 and float32_u, for which OxCaml \
  > requires the language extension small_numbers" small_numbers.log
  can have the types float32 and float32_u, for which OxCaml requires the language extension small_numbers
  $ for option in no_extensions upstream_compatible; do
  >   ocamlopt_lean -O3 -I _lean -extension-universe "$option" \
  >     -c Genext.lean > universe.log 2>&1
  >   echo "status $?"
  >   grep -o -F 'for which OxCaml requires the language extension' \
  >     universe.log | uniq
  > done
  status 2
  for which OxCaml requires the language extension
  status 2
  for which OxCaml requires the language extension
  $ test ! -e Genext.cmi
  $ test ! -e Genext.cmx
  $ for option in stable beta alpha; do
  >   ocamlopt_lean -O3 -I _lean -extension-universe "$option" \
  >     -c Genext.lean
  > done
  $ echo 'def genGreet (s : String) : String := s!"hi {s}"' > Genlib.lean
  $ echo 'type string = int' > genshadow.ml
  $ cat > genclient.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline (Genlib.gen_greet "ml")
  > END
  $ ocamlopt_lean -O3 -I _lean -c genshadow.ml
  $ ocamlopt_lean -O3 -I _lean -open Genshadow -pp 'sed s/val/value/' \
  >   Genlib.lean genclient.ml -o genclient.exe
  $ ./genclient.exe
  hi ml
  $ printf '%s\n' 'inductive Gentree where' \
  >   '  | node (children : List Gentree)' \
  >   'def genLeaf : Gentree := .node []' > Gentree.lean
  $ cat > gentreeclient.ml <<END
  > let size (Gentree.Node children) = List.length children
  > 
  > let () =
  >   Lean_program.start ();
  >   Printf.printf "%d\n" (size Gentree.gen_leaf)
  > END
  $ ocamlopt_lean -O3 -I _lean -unboxed-types -c Gentree.lean
  $ ocamlopt_lean -O3 -I _lean Gentree.cmx gentreeclient.ml -o gentree.exe
  $ ./gentree.exe
  0

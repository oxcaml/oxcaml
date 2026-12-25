If a unit was compiled against a version of another unit different from
the one given to the link, the link is rejected with a message that names
both files.

  $ mkdir libver
  $ cd libver
  $ printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 1\n' > Vera.lean
  $ echo 'let x = Vera.one' > client.ml
  $ ocamlopt_lean -O3 -lean-library ../small_library -c Vera.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -c client.ml
  $ printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 5\n' > Vera.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -c Vera.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library Vera.cmx client.cmx \
  >   -o v.exe > ../link.log 2>&1
  [2]
  $ grep -o -F \
  >   'client.cmx was compiled against a version of unit Vera different' \
  >   ../link.log
  client.cmx was compiled against a version of unit Vera different

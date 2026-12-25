A directory whose name cannot appear in LEAN_PATH is rejected for Lean
code. A manifest is accepted by a compilation, and rejected by the command
that makes a library, before anything is written. An object compiled by
the command is linked directly instead of being looked up in the search
path, where another object of the same name could come first.

  $ mkdir -p 'limits/col:on' limits/pkg/pkg
  $ cd limits
  $ printf 'prelude\nimport Init.Data.Repr\ndef x : Nat := 1\n' > Lim.lean
  $ : > manifest
  $ MANIFEST_FILES_ROOT=. ocamlopt_lean -O3 -lean-library ../small_library \
  >   -I-manifest manifest -c Lim.lean
  $ MANIFEST_FILES_ROOT=. ocamlopt_lean -H-manifest manifest \
  >   -lean-make-library made -lean-modules Init.Prelude > ../make.log 2>&1
  [2]
  $ grep -o 'cannot be given when a Lean library is made' ../make.log
  cannot be given when a Lean library is made
  $ test ! -e made
  $ ocamlopt_lean -O3 -lean-library ../small_library -I col:on -c Lim.lean \
  >   > ../colon.log 2>&1
  [2]
  $ grep -o 'has a colon in its name' ../colon.log
  has a colon in its name
  $ printf 'prelude\nimport Init.Data.Repr\ndef which : Nat := 1\n' \
  >   > pkg/Nest.lean
  $ printf 'prelude\nimport Init.Data.Repr\ndef which : Nat := 2\n' \
  >   > pkg/pkg/Nest.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -c pkg/pkg/Nest.lean
  $ echo 'let () = print_endline (Lean_types.Nat.to_string Nest.which)' \
  >   > usenest.ml
  $ ocamlopt_lean -O3 -lean-library ../small_library -c pkg/Nest.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -I pkg -c usenest.ml
  $ ocamlopt_lean -O3 -lean-library ../small_library -nocwd pkg/Nest.lean \
  >   ./usenest.cmx -o nest
  $ ./nest
  1

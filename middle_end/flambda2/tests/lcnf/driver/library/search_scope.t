The directories added to the search path by the compilation of one file of
a command are not searched for the next file. A directory named twice is
searched once. The check for modules compiled twice also covers the
current directory, which OxCaml searches too.

  $ mkdir -p libscope/other libscope/sub
  $ cd libscope
  $ printf 'prelude\nimport Init.Data.Repr\ndef a : Nat := 1\n' > Scopea.lean
  $ printf 'prelude\nimport Init.Data.Repr\ndef n : Nat := 2\n' \
  >   > other/Scopen.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library \
  >   -c Scopea.lean other/Scopen.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -I ../small_library \
  >   -c Scopea.lean other/Scopen.lean
  $ for dir in . sub; do
  >   printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 1\n' \
  >     > "$dir/Scopec.lean"
  >   ocamlopt_lean -O3 -lean-library ../small_library -c "$dir/Scopec.lean"
  > done
  $ printf 'prelude\nimport Scopec\ndef two : Nat := one + 1\n' \
  >   > sub/Scoped.lean
  $ ocamlopt_lean -O3 -lean-library ../small_library -c sub/Scoped.lean \
  >   > ../twice.log 2>&1
  [2]
  $ grep -o -F 'which is compiled in both sub and .' ../twice.log
  which is compiled in both sub and .

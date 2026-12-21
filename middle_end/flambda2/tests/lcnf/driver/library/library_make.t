-lean-make-library builds a complete library, and writes only into a
directory that does not exist or is empty. The rule of small_library runs
ocamlopt_lean -lean-make-library small_library -lean-modules Init.Data.Repr.

  $ ls small_library/COMPLETE small_library/lean_lib.cmxa \
  >   small_library/Init__Prelude.cmx
  small_library/COMPLETE
  small_library/Init__Prelude.cmx
  small_library/lean_lib.cmxa
  $ mkdir notempty
  $ echo file > notempty/file
  $ ocamlopt_lean -O3 -lean-make-library notempty -lean-modules Init.Prelude \
  >   > make.log 2>&1
  [2]
  $ grep -o 'notempty exists and is not an empty directory' make.log
  notempty exists and is not an empty directory
  $ ls notempty
  file

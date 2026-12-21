-lean-deps prints the modules imported by each Lean file, as
ocamldep -modules does, and writes no file. This holds even when none of
the imported modules has been compiled and there is no Lean directory or
library.

  $ rm -rf _lean
  $ mkdir deps
  $ printf 'import Std.Data.HashMap\nimport Mine.Helper\ndef x : Nat := 1\n' \
  >   > deps/Two.lean
  $ printf 'def y : Nat := 2\n' > deps/None.lean
  $ printf 'prelude\nimport Init.Core\ndef z : Nat := 3\n' > deps/Prelude.lean
  $ printf 'module\nimport Init.Core\npublic def w : Nat := 4\n' \
  >   > deps/Modfile.lean
  $ printf 'module\npublic import allowed\n' > deps/Allowed.lean
  $ printf 'prelude\nimport «module»\n' > deps/Quoted.lean
  $ find deps | sort > deps.before
  $ (cd deps && ocamlopt_lean -lean-deps Two.lean None.lean Prelude.lean \
  >   Modfile.lean Allowed.lean Quoted.lean 2> ../deps.log)
  Two.lean: Init Std.Data.HashMap Mine.Helper
  None.lean: Init
  Prelude.lean: Init.Core
  Modfile.lean: -lean-module Init Init.Core
  Allowed.lean: -lean-module Init allowed
  Quoted.lean: module
  $ find deps | sort > deps.after
  $ cmp deps.before deps.after
  $ test ! -e _lean
  $ printf 'import\n' > deps/Bad.lean
  $ (cd deps && ocamlopt_lean -lean-deps None.lean Bad.lean) > bad.log 2>&1
  [2]
  $ grep -q -F 'Bad.lean' bad.log

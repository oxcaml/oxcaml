Support for Lean is experimental, and a command enables it with
-experimental-lean. Without it, a command that is given Lean input, or an
option that runs Lean, is rejected, and nothing is written. The compiler has
this option and its negation for the whole of the backend, and no other.

  $ ocamlopt.opt -help | grep -o -E -e '-[a-z-]*experimental-lean[a-z-]*'
  -experimental-lean
  -no-experimental-lean
  $ echo 'def value : Nat := 123' > Gated.lean
  $ ocamlopt.opt -c Gated.lean > default.log 2>&1
  [2]
  $ grep -o 'Gated.lean: support for Lean .*' default.log
  Gated.lean: support for Lean is experimental, and requires -experimental-lean.

ocamlopt_lean gives -experimental-lean, which a later option overrides.

  $ ocamlopt_lean -O3 -I _lean -c Gated.lean
  $ cp _lean/Gated.lcnf .
  $ ocamlopt_lean -a Gated.cmx -o gated.cmxa
  $ echo 'let () = print_endline "plain"' > plain.ml
  $ refused () {
  >   ocamlopt_lean -O3 -I _lean -no-experimental-lean "$@" > refused.log 2>&1
  >   echo "exit $?"
  >   grep -o -E '[^ ]*: (support for Lean|it has code compiled from) .*' \
  >     refused.log
  > }
  $ touch refused.log before after
  $ find . | sort > before
  $ refused -c Gated.lean
  exit 2
  Gated.lean: support for Lean is experimental, and requires -experimental-lean.
  $ refused -c Gated.lcnf
  exit 2
  Gated.lcnf: support for Lean is experimental, and requires -experimental-lean.
  $ refused -lean-deps Gated.lean
  exit 2
  -lean-deps: support for Lean is experimental, and requires -experimental-lean.
  $ refused -lean-make-library made -lean-modules Init.Prelude
  exit 2
  -lean-make-library: support for Lean is experimental, and requires -experimental-lean.
  $ refused -lean-export-library made -lean-modules Init.Prelude
  exit 2
  -lean-export-library: support for Lean is experimental, and requires -experimental-lean.
  $ find . | sort > after
  $ cmp before after

A link is rejected if a file has code compiled from Lean, and otherwise needs
no option.

  $ refused Gated.cmx -o gated.exe
  exit 2
  Gated.cmx: it has code compiled from Lean. Support for Lean is experimental, and requires -experimental-lean.
  $ refused gated.cmxa plain.ml -o gated.exe
  exit 2
  gated.cmxa: it has code compiled from Lean. Support for Lean is experimental, and requires -experimental-lean.
  $ refused -lean-task-fibers plain.ml -o plain.exe
  exit 2
  -lean-task-fibers: support for Lean is experimental, and requires -experimental-lean.
  $ ocamlopt_lean -no-experimental-lean plain.ml -o plain.exe
  $ ./plain.exe
  plain

OCAMLPARAM and the universes of experimental features select it too.

  $ OCAMLPARAM=_,experimental-lean=1 ocamlopt_lean -no-experimental-lean -O3 \
  >   -I _lean -c Gated.lean
  $ ocamlopt_lean -experimental-universe=none \
  >   -experimental-universe=ai-reviewed -O3 -I _lean -c Gated.lean
  $ OCAMLPARAM=_,experimental-lean=0 ocamlopt_lean -O3 -I _lean \
  >   -c Gated.lean > disabled.log 2>&1
  [2]
  $ grep -o 'requires -experimental-lean' disabled.log
  requires -experimental-lean

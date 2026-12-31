With the Lean directory, the files that Lean can write for a module are
removed before Lean runs. A compilation of a module that imports it then
never reads a file of an earlier compilation beside the new .olean file.
A compilation in which Lean writes only some of the files of a module is
rejected, and the files that Lean wrote are removed.

Lean writes no .ir file when its option compiler.postponeCompile is true
at the end of the file. The macro of Cakes calls the function of Probe
when Cakes is compiled, and Lean runs that function from the .ir file of
Probe.

  $ write_probe () {
  >   printf '%s\n' module prelude 'public import Init.Prelude' \
  >     "@[noinline] public meta def answer (_ : Unit) : String := \"$1\"" \
  >     > Probe.lean
  > }
  $ cat > Cakes.lean <<'END'
  > prelude
  > import Init.Meta.Defs
  > import Probe
  > macro "answerStr" : term => pure (Lean.Syntax.mkStrLit (answer ()))
  > def baked : String := answerStr
  > END
  $ cat > client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   print_endline (Probe.answer ());
  >   print_endline Cakes.baked
  > END
  $ write_probe first
  $ ocamlopt_lean -O3 -I _lean -c Probe.lean
  $ write_probe second
  $ ocamlopt_lean -O3 -I _lean -leanopt -Dcompiler.postponeCompile=true \
  >   -c Probe.lean > postponed.log 2>&1
  [2]
  $ grep -o 'Lean wrote [^ ]* [^ ]* but not' postponed.log
  Lean wrote _lean/Probe.olean.server, _lean/Probe.olean.private but not
  $ grep -o 'but not [^ ]* [^ ]*ir.sig' postponed.log
  but not _lean/Probe.ir, _lean/Probe.ir.sig
  $ ls _lean | grep -c -e '^Probe\.olean' -e '^Probe\.ir'
  0
  [1]

The module that imports Probe is not compiled until Probe is.

  $ ocamlopt_lean -O3 -I _lean -c Cakes.lean > cakes.log 2>&1
  [2]
  $ ocamlopt_lean -O3 -I _lean -c Probe.lean Cakes.lean
  $ ocamlopt_lean -O3 -I _lean Probe.cmx Cakes.cmx client.ml -o client.exe
  $ ./client.exe
  second
  second

A file that no longer starts with module has only its .olean file.

  $ printf '%s\n' module prelude 'public import Init.Prelude' \
  >   'public def one : Nat := 1' > Plainer.lean
  $ ocamlopt_lean -O3 -I _lean -c Plainer.lean
  $ ls _lean | grep -e '^Plainer\.olean' -e '^Plainer\.ir'
  Plainer.ir
  Plainer.ir.sig
  Plainer.olean
  Plainer.olean.private
  Plainer.olean.server
  $ printf '%s\n' prelude 'import Init.Prelude' 'def one : Nat := 1' \
  >   > Plainer.lean
  $ ocamlopt_lean -O3 -I _lean -c Plainer.lean
  $ ls _lean | grep -e '^Plainer\.olean' -e '^Plainer\.ir'
  Plainer.olean

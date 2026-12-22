The driver cannot prevent a command from writing the files of a module
while another command runs, and rejects what it observes. The script
interleave runs Lean for a command and then, after the call of Lean whose
arguments have the word BARRIER, runs a second compilation of the module A.
In the first case A is compiled again after Lean has read it for B and
before the exporter reads it. In the second case, two commands compile A to
one prefix, and the second runs between the export and the compilation of
the first. A file of a module that the command does not need is never an
error. Where the names of files ignore case, as on macOS, the first message
names the file A.lean-deps. The exporter looks for lean beside interleave and
then on the path.

  $ case ${LEAN:-lean} in */*) PATH=$(dirname "$LEAN"):$PATH ;; esac
  $ rm -rf race
  $ mkdir -p race/src1 race/src2 race/out
  $ for i in 1 2; do
  >   cat > race/src$i/A.lean <<END
  > prelude
  > import Init.Data.Repr
  > @[noinline] def f (n : Nat) : Nat := n + $i
  > @[inline] def g (n : Nat) : Nat := n + $i
  > END
  > done
  $ cat > race/B.lean <<END
  > prelude
  > import A
  > import Init.Data.Repr
  > def report (n : Nat) : String := Std.Format.pretty (repr [f n, g n])
  > END
  $ {
  >   echo '#!/bin/sh'
  >   printf 'exec'
  >   printf ' %s' ocamlopt_lean -O3 -lean-library ../small_library \
  >     -o out/a.cmx -c src2/A.lean
  >   echo
  > } > race/second
  $ cat > race/interleave <<'END'
  > #!/bin/sh
  > "$REAL_LEAN" "$@" || exit
  > case " $* " in
  >   *" $BARRIER "*) sh ./second > second.log 2>&1 ;;
  > esac
  > END
  $ chmod +x race/interleave
  $ export REAL_LEAN="${LEAN:-lean}"
  $ (cd race && ocamlopt_lean -O3 -lean-library ../small_library \
  >   -o out/a.cmx -c src1/A.lean)
  $ export BARRIER=B.lean
  $ (cd race && ocamlopt_lean -O3 -lean-library ../small_library \
  >   -lean ./interleave -I out -c B.lean) > import.log 2>&1
  [2]
  $ grep -c 'out/[aA]\.lean-deps changed while the command ran' import.log
  1
  $ export BARRIER=--only
  $ (cd race && ocamlopt_lean -O3 -lean-library ../small_library \
  >   -lean ./interleave -o out/a.cmx -c src1/A.lean) > prefix.log 2>&1
  [2]
  $ grep -o -F 'out/A.olean changed while the command ran' prefix.log
  out/A.olean changed while the command ran

A file of a module that the command does not need, in a searched directory,
is not an error, although it cannot be read. Here it is a directory.

  $ mkdir -p race/other/B.lean-deps
  $ (cd race && ocamlopt_lean -O3 -lean-library ../small_library -I other \
  >   -o out/a.cmx -c src1/A.lean)

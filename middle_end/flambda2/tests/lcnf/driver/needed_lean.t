The driver rejects a Lean that is not the version that the compiler needs,
before it runs anything else: an older version, another nightly, or a build
from another commit. It accepts the Lean in use, and a Lean built from the
sources of the needed version, which prints the description "pre" and no
commit. In each case, Lean is a script that prints one line for --version
and fails with status 3 otherwise.

  $ target=x86_64-unknown-linux-gnu
  $ other=", $target, commit 0123456789abcdef0123456789abcdef01234567,"
  $ other="$other Release)"
  $ lean=$PWD/neededlean/lean
  $ probe() {
  >   (cd neededlean && ocamlopt_lean -O3 -lean "$lean" -c Probe.lean)
  > }
  $ present=$("${LEAN:-lean}" --version)
  $ numbers=$(echo "$present" \
  >   | sed -n 's/^Lean (version \([0-9][0-9.]*\).*/\1/p')
  $ mkdir neededlean
  $ printf '%s\n' '#!/bin/sh' \
  >   'if [ "$1" = --version ]; then cat "$0.version"; else exit 3; fi' \
  >   > neededlean/lean
  $ chmod +x neededlean/lean
  $ echo 'def x : Nat := 1' > neededlean/Probe.lean

The driver records the version, then runs Lean to compile the exporter.

  $ for line in "$present" "Lean (version $numbers-pre, $target, Release)"; do
  >   echo "$line" > neededlean/lean.version
  >   rm -rf neededlean/_lean
  >   probe > accepted.log 2>&1
  >   echo "status $?"
  >   grep -o -F 'failed (exit status 3)' accepted.log
  >   grep -c -x -F -e "lean $line" neededlean/_lean/VERSION
  > done
  status 2
  failed (exit status 3)
  1
  status 2
  failed (exit status 3)
  1

The version that Lean prints and the name of the needed toolchain are
written NUMBERS and TOOLCHAIN in the output below.

  $ needed=$(ocamlopt_lean -lean-version)
  $ for line in "Lean (version 4.0.0$other" \
  >   "Lean (version $numbers-nightly-2000-01-01$other" \
  >   "Lean (version $numbers-pre$other" "Lean (version $numbers-pre"; do
  >   echo "$line" > neededlean/lean.version
  >   rm -rf neededlean/_lean
  >   probe > rejected.log 2>&1
  >   echo "status $?"
  >   grep -o -F 'is not the version of Lean that this compiler needs' \
  >     rejected.log
  >   probe > rejected.log 2>&1
  >   echo "status $?"
  >   grep -o -F -e "$line" rejected.log | sed "s/$numbers/NUMBERS/"
  >   probe > rejected.log 2>&1
  >   echo "status $?"
  >   grep -o -F "$needed, whose name ocamlopt" rejected.log \
  >     | sed "s|$needed|TOOLCHAIN|"
  >   test ! -e neededlean/_lean/VERSION || echo recorded
  > done
  status 2
  is not the version of Lean that this compiler needs
  status 2
  Lean (version 4.0.0, x86_64-unknown-linux-gnu, commit 0123456789abcdef0123456789abcdef01234567, Release)
  status 2
  TOOLCHAIN, whose name ocamlopt
  status 2
  is not the version of Lean that this compiler needs
  status 2
  Lean (version NUMBERS-nightly-2000-01-01, x86_64-unknown-linux-gnu, commit 0123456789abcdef0123456789abcdef01234567, Release)
  status 2
  TOOLCHAIN, whose name ocamlopt
  status 2
  is not the version of Lean that this compiler needs
  status 2
  Lean (version NUMBERS-pre, x86_64-unknown-linux-gnu, commit 0123456789abcdef0123456789abcdef01234567, Release)
  status 2
  TOOLCHAIN, whose name ocamlopt
  status 2
  is not the version of Lean that this compiler needs
  status 2
  Lean (version NUMBERS-pre
  status 2
  TOOLCHAIN, whose name ocamlopt

The exporter reads the modules of Lean's libraries in the toolchain of
the Lean that runs it, as the elaboration does. The variable LEAN_SYSROOT,
which lake env sets, does not change that. Here it names an empty
directory.

  $ mkdir sysroot
  $ echo 'def sysrootProbe : Nat := 1' > Sysrootprobe.lean
  $ LEAN_SYSROOT=$PWD/sysroot ocamlopt_lean -O3 -I _lean -c Sysrootprobe.lean
  $ ls Sysrootprobe.cmx
  Sysrootprobe.cmx

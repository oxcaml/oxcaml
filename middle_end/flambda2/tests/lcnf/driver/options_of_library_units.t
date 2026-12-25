Later commands that use the Lean directory reuse the units of Lean's
libraries and their archive. A command therefore records in them nothing
that it is given for its own units or for its own link: its C objects (an
object file, -cclib), its C options (-ccopt), -linkall,
-requires-metaprogramming and -rectypes. OxCaml records each of these in a
file that it writes for a unit or in an archive that it creates, and a
later command reads them there.

One command with a new Lean directory builds a program that calls a C
function of the program. The object file is linked once, since the archive
of the directory does not record it. The archive forces the link of no
unit.

  $ mkdir recorded
  $ cd recorded
  $ cat > Pick.lean <<END
  > @[extern "pick_second"] opaque pickSecond (a b : UInt32) : UInt32
  > def main : IO Unit := IO.println (pickSecond 1 42)
  > END
  $ cat > pick_stubs.c <<END
  > #include <stdint.h>
  > uint32_t pick_second(uint32_t a, uint32_t b) { return b; }
  > END
  $ ocamlopt_lean -O3 -c pick_stubs.c
  $ ocamlopt_lean -O3 -linkall -rectypes -ccopt -L. -cclib -lm pick_stubs.o \
  >   Pick.lean -o pick.exe
  $ ./pick.exe
  42
  $ ocamlobjinfo.opt _lean/lean_lib.cmxa > archive.info
  $ grep 'Extra C' archive.info
  Extra C object files:
  Extra C options:
  $ grep -c 'Force link: YES' archive.info
  0
  [1]

A later program is compiled without -rectypes and links with the same
directory once the object file has been removed.

  $ rm pick_stubs.o
  $ echo 'def main : IO Unit := IO.println "later"' > Later.lean
  $ ocamlopt_lean -O3 Later.lean -o later.exe
  $ ./later.exe
  later

A command with -requires-metaprogramming compiles a unit of Lean's
libraries. A later link is accepted without -uses-metaprogramming. The
library module of the check is one that the user did not compile: Lean
finds it in the Lean directory.

  $ echo '@[noinline] def marked (n : Nat) : Nat := n + 1' > Marked.lean
  $ "${LEAN:-lean}" -o _lean/Marked.olean Marked.lean
  $ cat > Usesmarked.lean <<END
  > import Marked
  > def useMarked (n : Nat) : Nat := marked n
  > END
  $ ocamlopt_lean -O3 -extension runtime_metaprogramming \
  >   -requires-metaprogramming -c Usesmarked.lean
  $ grep -c '^Marked$' _lean/LIBRARY
  1
  $ ocamlopt_lean -O3 Later.lean -o later.exe
  $ ./later.exe
  later

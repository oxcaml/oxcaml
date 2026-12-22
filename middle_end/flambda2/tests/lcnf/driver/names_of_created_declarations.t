The lowering creates declarations under names that Lean derives from the
name of a declaration: its boxed version and its boxed constants. The
export fails where another declaration has such a name, since the code
refers to these declarations by name. The first program declares a theorem
under the name of a boxed constant of another declaration. In the second, a
module declares g._boxed, another declares g, which has a boxed version,
and a third imports both and applies g partially.

Lean's compiler also creates declarations under derived names: boxed
versions, lifted functions, functions without the arguments that are not
used. A module can declare a constant under the name of such a declaration
of another module. Lean compiles the program if the constant is exported
under another C name. The exporter refers to a declaration by its name, so
the export of a module that imports both fails: where an external function
is that constant (the third and fourth programs), and where the code refers
to the name (the fifth).

The sixth program is the second with a function of 17 parameters, which has
a boxed version for that reason alone: a closure of a function of more than
16 parameters calls the boxed version, which takes the arguments in an
array.

The seventh program is the fifth in files under module, with the module of
the constant imported first. Lean then lists the constant among the compiled
declarations of its module too, and gives that module for the name wherever
it is asked. The export finds the second declaration in the code that Lean
stored for the other module.

A program can also declare a constant under a derived name in the module of
the other declaration. Lean compiles both under the one name and keeps one
code, so one of the two runs in place of the other. In the eighth program
the theorem states that keep returns 3, and the code of keep calls the
declared keep._redArg, which returns 5. The module is rejected, whichever
of the two declarations comes first (the ninth program), and for a lifted
function too (the tenth).

A constant that Lean does not compile, such as a theorem or a constructor,
leaves the code of the derived declaration under its name. The exporter
would take the closed term x._closed_0 for the theorem of the eleventh
program, and compute it at each use. In the twelfth, Lean's compiler
compiles the constructor g._at_.f.spec_0 as a call of the specialisation of
that name, so get (mk n) is not n. Both modules are rejected. A name of
such a form that no derived declaration has is accepted (Closednames.lean
in the tests of the parent directory).

  $ cat > Createdconst.lean <<'END'
  > @[noinline] def get (p : Nat × UInt32) : Nat := p.1 + p.2.toNat
  > @[noinline] def foo (n : Nat) : Nat := get (n, 777)
  > theorem foo._boxed_const_1 : True := trivial
  > END
  $ ocamlopt_lean -O3 -I _lean -c Createdconst.lean > createdconst.log 2>&1
  [2]
  $ grep -o -F 'creates a declaration named foo._boxed_const_1' createdconst.log
  creates a declaration named foo._boxed_const_1
  $ cat > Createda.lean <<'END'
  > @[noinline] def g._boxed (n m : Nat) : Nat := n + m + 1000
  > END
  $ cat > Createdb.lean <<'END'
  > @[noinline] def g (x : UInt8) (n : Nat) : Nat := x.toNat + n
  > END
  $ cat > Createdc.lean <<'END'
  > import Createda
  > import Createdb
  > @[noinline] def app (f : Nat → Nat) : Nat := f 1
  > def both : Nat := app (g 2) + g._boxed 1 2
  > END
  $ ocamlopt_lean -O3 -I _lean -c Createda.lean Createdb.lean
  $ ocamlopt_lean -O3 -I _lean -c Createdc.lean > createdc.log 2>&1
  [2]
  $ grep -o -F \
  >   'the name of a declaration and of the boxed version of g' \
  >   createdc.log
  the name of a declaration and of the boxed version of g
  $ cat > Createdd.lean <<'END'
  > @[noinline, export created_boxed]
  > def pick._boxed (v j : Nat) : Nat := 1000 + v + j
  > END
  $ cat > Createde.lean <<'END'
  > @[noinline] def pick (v j : Nat) : Nat := v + j
  > END
  $ cat > Createdf.lean <<'END'
  > import Createdd
  > import Createde
  > @[extern "created_boxed"] opaque wrapper (v j : Nat) : Nat
  > def main : IO Unit := do
  >   IO.println (wrapper 1 2)
  >   IO.println (pick 11 12)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Createdd.lean Createde.lean
  $ ocamlopt_lean -O3 -I _lean -c Createdf.lean > createdf.log 2>&1
  [2]
  $ grep -o -F \
  >   'the module Createde has another declaration named pick._boxed' \
  >   createdf.log
  the module Createde has another declaration named pick._boxed
  $ cat > Createdg.lean <<'END'
  > @[noinline, export created_lifted]
  > def sum._lam_0 (v j : Nat) : Nat := 1000 + v + j
  > END
  $ cat > Createdh.lean <<'END'
  > @[noinline] def run (k : Nat → Nat) : Nat := k 1 + k 2
  > @[noinline] def sum (c : Nat × Nat) : Nat :=
  >   let v := c.2
  >   run (fun j => v + j)
  > END
  $ cat > Createdi.lean <<'END'
  > import Createdg
  > import Createdh
  > @[extern "created_lifted"] opaque wrapper (v j : Nat) : Nat
  > def main : IO Unit := do
  >   IO.println (wrapper 1 2)
  >   IO.println (sum (0, 10))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Createdg.lean Createdh.lean
  $ ocamlopt_lean -O3 -I _lean -c Createdi.lean > createdi.log 2>&1
  [2]
  $ grep -o -F \
  >   'the module Createdh has another declaration named sum._lam_0' \
  >   createdi.log
  the module Createdh has another declaration named sum._lam_0
  $ cat > Createdj.lean <<'END'
  > @[noinline, export created_reduced]
  > def keep._redArg (n : Nat) : Nat := 1000 + n
  > END
  $ cat > Createdk.lean <<'END'
  > @[noinline] def keep (_α : Type) (n : Nat) : Nat := n + 1
  > END
  $ cat > Createdl.lean <<'END'
  > import Createdj
  > import Createdk
  > def main (args : List String) : IO Unit :=
  >   IO.println (keep Nat args.length)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Createdj.lean Createdk.lean
  $ ocamlopt_lean -O3 -I _lean -c Createdl.lean > createdl.log 2>&1
  [2]
  $ grep -o -F 'the name keep._redArg has two declarations' createdl.log
  the name keep._redArg has two declarations
  $ cat > Createdm.lean <<'END'
  > @[noinline, export created_wide]
  > def wide._boxed (n : Nat) : Nat := n + 1000
  > @[noinline] def other (n : Nat) : Nat := wide._boxed n
  > END
  $ cat > Createdn.lean <<'END'
  > @[noinline] def wide (a b c d e f g h i j k l m n o p q : Nat) : List Nat :=
  >   [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q]
  > END
  $ cat > Createdo.lean <<'END'
  > import Createdm
  > import Createdn
  > @[noinline] def app (f : Nat → List Nat) : List Nat := f 17
  > def main : IO Unit := do
  >   IO.println (other 7)
  >   IO.println (app (wide 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Createdm.lean Createdn.lean
  $ ocamlopt_lean -O3 -I _lean -c Createdo.lean > createdo.log 2>&1
  [2]
  $ grep -o -F \
  >   'the name of a declaration and of the boxed version of wide' \
  >   createdo.log
  the name of a declaration and of the boxed version of wide
  $ cat > Createdp.lean <<'END'
  > module
  > @[noinline, export created_reduced_under]
  > public def hold._redArg (n : Nat) : Nat := 1000 + n
  > END
  $ cat > Createdq.lean <<'END'
  > module
  > @[noinline] public def hold (_α : Type) (n : Nat) : Nat := n + 1
  > END
  $ cat > Createdr.lean <<'END'
  > module
  > import Createdp
  > import Createdq
  > public def main (args : List String) : IO Unit :=
  >   IO.println (hold Nat args.length)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Createdp.lean Createdq.lean
  $ ocamlopt_lean -O3 -I _lean -c Createdr.lean > createdr.log 2>&1
  [2]
  $ grep -o -F \
  >   'the name hold._redArg has two declarations: a constant of the module' \
  >   createdr.log
  the name hold._redArg has two declarations: a constant of the module
  $ grep -o -F 'constant of the module Createdp' createdr.log
  constant of the module Createdp
  $ grep -o -F 'compiler created in the module Createdq' createdr.log
  compiler created in the module Createdq
  $ reject () {
  >   ocamlopt_lean -O3 -I _lean -c "$1.lean" > "$1.log" 2>&1
  >   echo "exit $?"
  >   grep -o -F -e "$2" "$1.log"
  > }
  $ cat > Createds.lean <<'END'
  > @[noinline] def keep {α : Type} (_a : α) (n : Nat) : Nat := 3 + n * 0
  > @[noinline] def keep._redArg (n : Nat) : Nat := 5 + n * 0
  > theorem keep3 (n : Nat) : keep () n = 3 := by simp [keep]
  > def main (args : List String) : IO Unit :=
  >   IO.println (keep () args.length)
  > END
  $ reject Createds \
  >   'the name keep._redArg has two declarations in this module: this one, and'
  exit 2
  the name keep._redArg has two declarations in this module: this one, and
  $ grep -o -F 'Createds.lean:2:0: module Createds, declaration keep._redArg' \
  >   Createds.log
  Createds.lean:2:0: module Createds, declaration keep._redArg
  $ grep -o -F 'one that Lean'"'"'s compiler made from another declaration' \
  >   Createds.log
  one that Lean's compiler made from another declaration
  $ grep -o -F 'Rename keep._redArg.' Createds.log
  Rename keep._redArg.
  $ cat > Createdt.lean <<'END'
  > @[noinline] def keep._redArg (n : Nat) : Nat := 3 + n
  > @[noinline] def keep {α : Type} (_a : α) (n : Nat) : Nat := 5 + n
  > theorem keep3 (n : Nat) : keep._redArg n = 3 + n := rfl
  > def main (args : List String) : IO Unit :=
  >   IO.println (keep._redArg args.length)
  > END
  $ reject Createdt \
  >   'the name keep._redArg has two declarations in this module: this one, and'
  exit 2
  the name keep._redArg has two declarations in this module: this one, and
  $ cat > Createdu.lean <<'END'
  > @[noinline] def apply (f : Nat → Nat) (n : Nat) : Nat := f n
  > @[noinline] def pick (k n : Nat) : Nat :=
  >   apply (fun x => if x == k then 3 + n else 4 + n) n
  > @[noinline] def pick._lam_0 (k n x : Nat) : Nat :=
  >   if x == k then 50 + n else 60 + n
  > theorem pick3 (n : Nat) : pick n n = 3 + n := by simp [pick, apply]
  > def main (args : List String) : IO Unit :=
  >   IO.println (pick args.length args.length)
  > END
  $ reject Createdu \
  >   'the name pick._lam_0 has two declarations in this module: this one, and'
  exit 2
  the name pick._lam_0 has two declarations in this module: this one, and
  $ cat > Createdv.lean <<'END'
  > @[noinline] def weigh (i : Nat) : Nat :=
  >   dbg_trace "weighing {i}"
  >   i + 1
  > @[noinline] def x (n : Nat) : Nat := weigh 7 + n
  > theorem x._closed_0 : True := trivial
  > def main (args : List String) : IO Unit := do
  >   IO.println (x args.length)
  >   IO.println (x (args.length + 1))
  > END
  $ reject Createdv 'declaration x._closed_0: the name x._closed_0 has two'
  exit 2
  declaration x._closed_0: the name x._closed_0 has two
  $ grep -o -F 'this one, which Lean did not compile, and one that' \
  >   Createdv.log
  this one, which Lean did not compile, and one that
  $ cat > Createdw.lean <<'END'
  > @[specialize, noinline]
  > def g (f : Nat → Nat) (n : Nat) : Nat := f (f n) + n
  > inductive g._at_.f where
  >   | spec_0 (n : Nat)
  >   | other
  > @[noinline] def f (n : Nat) : Nat := g (fun x => x + n) n
  > @[noinline] def mk (n : Nat) : g._at_.f := .spec_0 n
  > @[noinline] def get : g._at_.f → Nat
  >   | .spec_0 n => n
  >   | .other => 0
  > theorem get_mk (n : Nat) : get (mk n) = n := rfl
  > def main (args : List String) : IO Unit := do
  >   IO.println (f args.length)
  >   IO.println (get (mk (args.length + 7)))
  > END
  $ reject Createdw \
  >   'declaration g._at_.f.spec_0: the name g._at_.f.spec_0 has two'
  exit 2
  declaration g._at_.f.spec_0: the name g._at_.f.spec_0 has two
  $ grep -o -F 'this one, which Lean did not compile, and one that' \
  >   Createdw.log
  this one, which Lean did not compile, and one that

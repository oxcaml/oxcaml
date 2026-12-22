Lean's compiler derives declarations from the declarations of a module, and
names them after those: f._redArg, f._lam_0, f._elam_0, f._closed_0,
f._boxed, f._boxed_const_1 and g._at_.f.spec_0. It keeps one code for a
name, and does not test that it made the name. A program that declares a
constant under such a name can therefore run the code of one declaration in
place of the code of another. A module that declares a constant with a name
of one of these forms is rejected, whether or not another declaration has
the name. The message names the constant and the component that the
compiler makes, and tells the user to rename the constant.

The first seven programs have one form each. In the first, the theorem
states that keep returns 3, and Lean's compiler makes keep call the
declared keep._redArg, which returns 5. The second declares a function
under the name of a lifted function, and the third under the name of a
function that Lean lifts in the base phase. Lean does not compile the
theorem of the fourth, so the code under its name would be that of a closed
term of x. The fifth and the sixth have the names of a boxed version and of
a boxed constant. The seventh declares a type and a constructor, which
together have the name of a specialisation.

  $ reject () {
  >   ocamlopt_lean -O3 -I _lean $3 -c "$1.lean" > "$1.log" 2>&1
  >   echo "exit $?"
  >   grep -o -F -e "$2" "$1.log"
  > }
  $ cat > Formreduced.lean <<'END'
  > @[noinline] def keep {α : Type} (_a : α) (n : Nat) : Nat := 3 + n * 0
  > @[noinline] def keep._redArg (n : Nat) : Nat := 5 + n * 0
  > theorem keep3 (n : Nat) : keep () n = 3 := by simp [keep]
  > def main (args : List String) : IO Unit :=
  >   IO.println (keep () args.length)
  > END
  $ reject Formreduced 'gives a name with the component _redArg to code'
  exit 2
  gives a name with the component _redArg to code
  $ grep -o -F \
  >   'Formreduced.lean:2:0: module Formreduced, declaration keep._redArg' \
  >   Formreduced.log
  Formreduced.lean:2:0: module Formreduced, declaration keep._redArg
  $ grep -o -F 'the name keep._redArg has a form that Lean' Formreduced.log
  the name keep._redArg has a form that Lean
  $ grep -o -F 'Rename keep._redArg.' Formreduced.log
  Rename keep._redArg.
  $ cat > Formlifted.lean <<'END'
  > @[noinline] def sum._lam_0 (v j : Nat) : Nat := 1000 + v + j
  > END
  $ reject Formlifted 'gives a name with the component _lam_0 to code'
  exit 2
  gives a name with the component _lam_0 to code
  $ cat > Formeager.lean <<'END'
  > @[macro_inline] def pick._elam_0 (n : Nat) : Nat := n + 1
  > END
  $ reject Formeager 'gives a name with the component _elam_0 to code'
  exit 2
  gives a name with the component _elam_0 to code
  $ cat > Formclosed.lean <<'END'
  > @[noinline] def weigh (i : Nat) : Nat :=
  >   dbg_trace "weighing {i}"
  >   i + 1
  > @[noinline] def x (n : Nat) : Nat := weigh 7 + n
  > theorem x._closed_0 : True := trivial
  > def main (args : List String) : IO Unit := do
  >   IO.println (x args.length)
  >   IO.println (x (args.length + 1))
  > END
  $ reject Formclosed 'gives a name with the component _closed_0 to code'
  exit 2
  gives a name with the component _closed_0 to code
  $ cat > Formboxed.lean <<'END'
  > @[noinline] def g._boxed (n m : Nat) : Nat := n + m + 1000
  > END
  $ reject Formboxed 'gives a name with the component _boxed to code'
  exit 2
  gives a name with the component _boxed to code
  $ cat > Formconst.lean <<'END'
  > @[noinline] def get (p : Nat × UInt32) : Nat := p.1 + p.2.toNat
  > @[noinline] def foo (n : Nat) : Nat := get (n, 777)
  > theorem foo._boxed_const_1 : True := trivial
  > END
  $ reject Formconst 'gives a name with the component _boxed_const_1 to code'
  exit 2
  gives a name with the component _boxed_const_1 to code
  $ cat > Formspecial.lean <<'END'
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
  $ reject Formspecial 'gives a name with the component _at_ to code'
  exit 2
  gives a name with the component _at_ to code
  $ grep -o -F 'Rename g._at_.f.' Formspecial.log
  Rename g._at_.f.

Every component of the name is tested, since Lean's compiler adds a
component to a name that it made, and puts its component before the macro
scopes of a hygienic name. The eighth program declares a private constant
under the name that Lean derives from the splitter of a matcher, which it
creates when a proof needs it. The ninth has the component in the middle of
the name of a constant of a file under module, and the tenth declares the
constant in a macro. The option that accepts unsafe casts does not accept
such a name.

  $ cat > Formprivate.lean <<'END'
  > def classify : Int → Nat
  >   | 5 => 1
  >   | -3 => 2
  >   | _ => 0
  > @[noinline] private def classify.match_1.splitter._redArg (x : Int)
  >     (h1 h2 : Unit → Nat) (h3 : Int → Unit → Unit → Nat) : Nat :=
  >   h1 () + h2 () + h3 x () () + x.toNat
  > theorem classify_le (i : Int) : classify i ≤ 2 := by
  >   unfold classify
  >   split <;> decide
  > END
  $ reject Formprivate \
  >   'the name classify.match_1.splitter._redArg has a form that Lean'
  exit 2
  the name classify.match_1.splitter._redArg has a form that Lean
  $ cat > Formmiddle.lean <<'END'
  > module
  > @[noinline] public def hold._redArg.next (n : Nat) : Nat := n + 1
  > END
  $ reject Formmiddle 'Rename hold._redArg.next.'
  exit 2
  Rename hold._redArg.next.
  $ cat > Formhygienic.lean <<'END'
  > macro "declare" : command => `(def helper._closed_3 : Nat := 5)
  > declare
  > END
  $ reject Formhygienic 'gives a name with the component _closed_3 to code'
  exit 2
  gives a name with the component _closed_3 to code
  $ reject Formreduced 'Rename keep._redArg.' -lean-allow-unsafe-casts
  exit 2
  Rename keep._redArg.

A name that is close to one of these forms is accepted. So are the names of
the constants that Lean itself adds for a recursive function
(count._unsafe_rec), for a type with a computed field (Tree._impl) and for
the constructor index of a type (Tree.ctorIdx._impl).

  $ cat > Formsnear.lean <<'END'
  > @[noinline] def keep.redArg (n : Nat) : Nat := n + 1
  > @[noinline] def keep._lam_x (n : Nat) : Nat := n + 2
  > @[noinline] def keep._closed (n : Nat) : Nat := n + 3
  > @[noinline] def keep.spec_0 (n : Nat) : Nat := n + 4
  > @[noinline] def keep._boxed_const (n : Nat) : Nat := n + 5
  > partial def count (n : Nat) : Nat :=
  >   if n == 0 then 0 else count (n - 1) + 1
  > inductive Tree where
  >   | leaf
  >   | node (l r : Tree)
  > with
  >   @[computed_field] size : Tree → Nat
  >     | .leaf => 1
  >     | .node l r => l.size + r.size
  > def main (args : List String) : IO Unit :=
  >   let n := args.length
  >   IO.println [keep.redArg n, keep._lam_x n, keep._closed n, keep.spec_0 n,
  >     keep._boxed_const n, count (n + 3), (Tree.node .leaf .leaf).size,
  >     (Tree.node .leaf .leaf).ctorIdx]
  > END
  $ ocamlopt_lean -O3 -I _lean Formsnear.lean -o formsnear.exe
  $ ./formsnear.exe
  [1, 2, 3, 4, 5, 3, 2, 1]

Lean's compiler ends the name of a specialisation with the component
spec_N, which the name of a constant can have. With the constants g.spec_0
and h.spec_0, it makes two declarations under the name
f._at_.g.spec_0._at_.h.spec_0.spec_0. One is f, specialised for the
specialisation of g.spec_0 for h. It takes an A. The other is the
specialisation of f for g, specialised for h.spec_0. It takes a B. Lean
prints the same code for the two, and OxCaml numbers the constructor z of A
and that of B differently. A module in which Lean compiled two declarations
under one name is rejected, whatever the code of the two. The message names
the constants to rename. The option that accepts unsafe casts does not
accept the module.

  $ cat > Formtwice.lean <<'END'
  > inductive A where
  >   | x
  >   | y (n : Nat)
  >   | z
  > inductive B where
  >   | x
  >   | y
  >   | z
  >   | more (n : Nat)
  > @[specialize, noinline]
  > def f {α : Type} (k : α → Nat) (x : α) : Nat := k x + k x
  > @[nospecialize] def g (k : B → Nat) (x : B) : Nat := f k x
  > @[specialize, noinline]
  > def g.spec_0 (k : A → Nat) (x : A) : Nat := f k x + 1
  > @[noinline] def h (x : A) := g.spec_0 (fun m => m.ctorIdx) x
  > @[noinline] def h.spec_0 (x : B) := g (fun m => m.ctorIdx) x
  > def main (args : List String) : IO Unit := do
  >   IO.println (h (if args.isEmpty then .z else .x))
  >   IO.println (h.spec_0 (if args.isEmpty then .z else .x))
  > END
  $ reject Formtwice 'Lean compiled two declarations under the name'
  exit 2
  Lean compiled two declarations under the name
  $ grep -o -F 'Formtwice.lean:16:0: module Formtwice, declaration f._at_' \
  >   Formtwice.log
  Formtwice.lean:16:0: module Formtwice, declaration f._at_
  $ grep -o -F 'the name f._at_.g.spec_0._at_.h.spec_0.spec_0 in' Formtwice.log
  the name f._at_.g.spec_0._at_.h.spec_0.spec_0 in
  $ grep -o -F 'Rename g.spec_0 and h.spec_0.' Formtwice.log
  Rename g.spec_0 and h.spec_0.
  $ reject Formtwice 'Rename g.spec_0 and h.spec_0.' -lean-allow-unsafe-casts
  exit 2
  Rename g.spec_0 and h.spec_0.

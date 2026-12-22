The check of casts trusts a proof that a function, a match or a parameter
binds. A module of the program is therefore rejected if one of its
declarations, or a declaration of the program that it uses, depends on a
proof that is not genuine: on sorry, on an axiom other than Lean's three
standard axioms, or on one of the other forms below. The message names the
declaration, what it depends on, the declaration that uses it if that is
another one, and the option that accepts the module.

Each program below passes such a proof to a function that does more than
cast its parameter, between two types that the check of casts cannot
compare, so the check of casts accepts it. The proof reaches the cast as
the argument of a function, of a local function that a let names or that
is passed to another function, as a field of a structure or of a value
that a match takes apart, through a match on the proof, through a method
of an instance, as the hypothesis of an if, and through the eliminator of
a proposition of the program. A definition that only casts was already
rejected by the check of casts, with its own message.

  $ module=0
  $ cat > proofprelude <<'END'
  > inductive Shape where
  >   | dot | circle (r : Nat) | square | rect (w h : Nat)
  > inductive Paint where | red | green | blue
  > inductive HList : List Type → Type 1 where
  >   | nil : HList []
  >   | cons {α : Type} {αs : List Type} : α → HList αs → HList (α :: αs)
  > abbrev Shapes := HList [Shape]
  > abbrev Paints := HList [Paint]
  > def Paints.index : Paints → Nat
  >   | .cons p _ => p.ctorIdx
  > def shapes : Shapes := .cons .square .nil
  > def first {α β : Type 1} (h : α = β) (p : α × Nat) : β := h ▸ p.1
  > END
  $ check () {
  >   while IFS= read -r form; do
  >     module=$((module + 1))
  >     { cat proofprelude
  >       printf '%s\n' "$form" | awk '{ gsub(/; /, "\n"); print }'
  >     } > "Proofform$module.lean"
  >     ocamlopt_lean -O3 -I _lean -c "Proofform$module.lean" \
  >       > "proofform$module.log" 2>&1
  >     echo "exit $?"
  >     grep -o -F -e "$1" "proofform$module.log"
  >   done
  > }
  $ check 'declaration g: the declaration uses `sorry`.' <<'END'
  > def g (x : Shapes) : Paints := first sorry (x, 0)
  > END
  exit 2
  declaration g: the declaration uses `sorry`.
  $ check 'declaration g: coerce changes the type of a value' <<END
  > def coerce {α β : Type 1} (h : α = β) (a : α) : β := h ▸ a; \
  > def g (x : Shapes) : Paints := coerce sorry x
  > END
  exit 2
  declaration g: coerce changes the type of a value
  $ check 'declaration g: the declaration uses the axiom allEqual.' <<END
  > axiom allEqual (α β : Type 1) : α = β; \
  > def g (x : Shapes) : Paints := first (allEqual _ _) (x, 0)
  > END
  exit 2
  declaration g: the declaration uses the axiom allEqual.
  $ check 'declaration g: the declaration uses the axiom same.' <<END
  > axiom same : Shapes = Paints; def g (x : Shapes) : Paints := \
  > let f := fun (_ : Unit) => @cast Shapes Paints; f () same x
  > axiom same : Shapes = Paints; def g (x : Shapes) : Paints := \
  > let f := fun h => cast h x; f same
  > axiom same : Shapes = Paints; def g (x : Shapes) : Paints := \
  > id (fun h => cast h x) same
  > axiom same : Shapes = Paints; \
  > def convert {α β : Type 1} (h : α = β) (a : α) : β := \
  > match β, h with | _, rfl => a; \
  > def g (x : Shapes) : Paints := convert same x
  > axiom same : Shapes = Paints; \
  > class Caster (α β : Type 1) where run : α = β → α → β; \
  > instance {α β : Type 1} : Caster α β := ⟨fun h a => h ▸ a⟩; \
  > def g (x : Shapes) : Paints := Caster.run same x
  > inductive Same : Type 1 → Type 1 → Prop where \
  > | refl {α : Type 1} : Same α α; \
  > axiom same : Same Shapes Paints; def g (x : Shapes) : Paints := \
  > match Paints, same with | _, .refl => x
  > END
  exit 2
  declaration g: the declaration uses the axiom same.
  exit 2
  declaration g: the declaration uses the axiom same.
  exit 2
  declaration g: the declaration uses the axiom same.
  exit 2
  declaration g: the declaration uses the axiom same.
  exit 2
  declaration g: the declaration uses the axiom same.
  exit 2
  declaration g: the declaration uses the axiom same.
  $ check ', which uses the axiom same.' <<END
  > axiom same : Shapes = Paints; \
  > structure Proved where mk :: (tag : Nat) (h : Shapes = Paints); \
  > def proved : Proved := ⟨1, same⟩; \
  > def g (x : Shapes) : Paints := first proved.h (x, 0)
  > axiom same : Shapes = Paints; \
  > def packed : { _u : Unit // Shapes = Paints } := ⟨(), same⟩; \
  > def g (x : Shapes) : Paints := match packed with \
  > | ⟨_, h⟩ => first h (x, 0)
  > axiom same : Shapes = Paints; \
  > instance known : Decidable (Shapes = Paints) := .isTrue same; \
  > def g (x : Shapes) : Paints := \
  > if h : Shapes = Paints then first h (x, 0) else .cons .red .nil
  > END
  exit 2
  , which uses the axiom same.
  exit 2
  , which uses the axiom same.
  exit 2
  , which uses the axiom same.
  $ grep -o -F 'declaration g: the declaration depends on proved' \
  >   proofform10.log
  declaration g: the declaration depends on proved
  $ grep -o -F -e "-lean-allow-unsafe-casts" proofform10.log
  -lean-allow-unsafe-casts

A proof by native_decide is an axiom that Lean declares for the proof. Here
a theorem has such a proof, and a function uses the theorem.

  $ check 'declaration g: the declaration depends on big, which uses' <<END
  > set_option trustEvalAsAxioms true; \
  > theorem big : 2 ^ 10 = 1024 := by native_decide; \
  > def g (x : Vector Nat (2 ^ 10)) : Vector Nat 1024 := big ▸ x
  > END
  exit 2
  declaration g: the declaration depends on big, which uses
  $ grep -o -F 'which `native_decide` declares for a proof' proofform13.log
  which `native_decide` declares for a proof

A theorem with sorry that nothing uses is not examined, so its module is
accepted. Neither is the definition of a proposition that Lean makes for a
theorem by recursion. Neither is a recursive instance of a class of
propositions, nor the definition f._unsafe_rec that Lean makes for such an
instance f: it is a proof, and has no code. A function of another module
that uses the theorem or the instance is rejected, and the message names
it. (A theorem that states that one constant is another is examined
although nothing uses it: see the csimp theorems below.)

  $ cat proofprelude - > Proofsource.lean <<'END'
  > theorem same : Shapes = HList [Paint] := sorry
  > theorem unfinished : ∀ n : Nat, n = n
  >   | 0 => by sorry
  >   | n + 1 => congrArg Nat.succ (unfinished n)
  > class Fits (n : Nat) : Prop where
  >   fits : n ≤ n + 1
  > instance fits : (n : Nat) → Fits n
  >   | 0 => by sorry
  >   | n + 1 => ⟨Nat.succ_le_succ (fits n).fits⟩
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofsource.lean > proofsource.log 2>&1
  $ cat > Proofuse.lean <<'END'
  > import Proofsource
  > def g (x : Shapes) : Paints := first same (x, 0)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofuse.lean > proofuse.log 2>&1
  [2]
  $ grep -o -F 'declaration g: the declaration depends on same, which uses' \
  >   proofuse.log
  declaration g: the declaration depends on same, which uses
  $ cat > Proofuselaw.lean <<'END'
  > import Proofsource
  > def bound (n : Nat) : { m : Nat // m ≤ m + 1 } := ⟨n, (fits n).fits⟩
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofuselaw.lean > proofuselaw.log 2>&1
  [2]
  $ grep -o -F 'declaration bound: the declaration depends on fits' \
  >   proofuselaw.log
  declaration bound: the declaration depends on fits
  $ grep -o -F 'which uses `sorry`' proofuselaw.log
  which uses `sorry`

A proof that unsafe code makes is not examined. Lean's kernel unfolds an
unsafe declaration and does not check that it ends, so unsafe code can
prove any statement: by an unsafe definition of a proposition, by a cast
of a value to a proof, or by a function that does not end. A module with
such a proof is accepted, and the behaviour of the program is undefined
where it reads a value after a cast by the proof. lcProof is an axiom of
Lean's libraries, and is rejected as any other axiom is.

  $ check 'which uses the axiom lcProof.' <<END
  > unsafe def g (x : Shapes) : Paints := first lcProof (x, 0)
  > END
  exit 2
  which uses the axiom lcProof.
  $ cat proofprelude - > Proofunsafe.lean <<'END'
  > unsafe def forged : Shapes = Paints := forged
  > unsafe def g (x : Shapes) : Paints := first forged (x, 0)
  > unsafe def loop (n : Nat) : { _u : Unit // Shapes = Paints } :=
  >   loop (n + 1)
  > unsafe def h (x : Shapes) : Paints := first (loop 0).property (x, 0)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofunsafe.lean > proofunsafe.log 2>&1

Lean compiles a recursive function f from an auxiliary definition
f._unsafe_rec, which its kernel unfolds without a check that it ends, and
which a program can name. A declaration that refers to the one of a
function of another group is rejected, wherever the reference is. In the
first program a proof unfolds it. In the second no proof names it: a
function that is not partial builds a value with a proof, and the kernel
unfolds the definition where it compares the type of that value with the
type that another function expects. Neither program has sorry, an axiom or
an unsafe declaration.

  $ cat proofprelude - > partialprelude <<'END'
  > instance : Inhabited Paints := ⟨.cons .red .nil⟩
  > partial def stream (n : Nat) : List Nat := 0 :: stream n
  > theorem noFix (l : List Nat) : l ≠ 0 :: l := by
  >   intro h
  >   have := congrArg List.length h
  >   simp at this
  > END
  $ cat partialprelude - > Proofpartial.lean <<'END'
  > partial def repaint (n : Nat) (x : Shapes) : Paints :=
  >   if n = 0 then
  >     first (absurd (show stream._unsafe_rec 0 = 0 :: stream._unsafe_rec 0
  >       from rfl) (noFix _)) (x, 0)
  >   else repaint (n - 1) x
  > def main (args : List String) : IO Unit :=
  >   IO.println (repaint args.length shapes).index
  > END
  $ cat partialprelude - > Proofconverted.lean <<'END'
  > def witness (s : List Nat) : { _u : Unit // s = s } := ⟨(), rfl⟩
  > def use (s : List Nat) (w : { _u : Unit // s = 0 :: s }) (x : Shapes) :
  >     Paints :=
  >   first (absurd w.property (noFix s)) (x, 0)
  > partial def repaint (n : Nat) (x : Shapes) : Paints :=
  >   if n = 0 then
  >     use (stream._unsafe_rec 0) (witness (stream._unsafe_rec 0)) x
  >   else repaint (n - 1) x
  > def main (args : List String) : IO Unit :=
  >   IO.println (repaint args.length shapes).index
  > END
  $ for m in partial converted; do
  >   ocamlopt_lean -O3 -I _lean -c Proof$m.lean > proof$m.log 2>&1
  >   echo "exit $?"
  >   grep -o -F 'refers to stream._unsafe_rec, which Lean made' \
  >     proof$m.log
  >   grep -o -F 'Refer to stream itself.' proof$m.log
  > done
  exit 2
  refers to stream._unsafe_rec, which Lean made
  Refer to stream itself.
  exit 2
  refers to stream._unsafe_rec, which Lean made
  Refer to stream itself.

Lean's compiler takes the code of a function f from a constant
f._unsafe_rec whenever one exists, and compiles a reference to that name as
a reference to f. It does not test that Lean made the constant, and a
program can declare the name with def. The name is therefore reserved: a
declaration of the program that has it, and that Lean did not make, is
rejected. In the first program the theorem is about the definition of
three, which is 3, and the code of three is the body of three._unsafe_rec,
which is 5. In the second the theorem and the function name
three._unsafe_rec, which is 3, and the code calls three, which is 5. The
attribute stops Lean compiling three._unsafe_rec under the name three.
Neither program has sorry, an axiom, a partial function or an unsafe
declaration.

  $ check 'three._unsafe_rec: the declaration has a reserved name.' <<END
  > @[macro_inline] def three._unsafe_rec (n : Nat) : Nat := 5 + n * 0; \
  > def three (n : Nat) : Nat := 3 + n * 0; \
  > theorem three3 (n : Nat) : three n = 3 := by simp [three]; \
  > def g (n : Nat) (x : Shapes) : Paints := \
  > match Nat.decEq (three n) 3 with | isTrue _ => .cons .red .nil \
  > | isFalse h => first (absurd (three3 n) h) (x, 0)
  > def three (n : Nat) : Nat := 5 + n * 0; \
  > @[macro_inline] def three._unsafe_rec (n : Nat) : Nat := 3 + n * 0; \
  > theorem three3 (n : Nat) : three._unsafe_rec n = 3 := by \
  > simp [three._unsafe_rec]; \
  > def g (n : Nat) (x : Shapes) : Paints := \
  > match Nat.decEq (three._unsafe_rec n) 3 with \
  > | isTrue _ => .cons .red .nil \
  > | isFalse h => first (absurd (three3 n) h) (x, 0)
  > END
  exit 2
  three._unsafe_rec: the declaration has a reserved name.
  exit 2
  three._unsafe_rec: the declaration has a reserved name.
  $ nameform=$module
  $ grep -o -F 'Rename three._unsafe_rec.' proofform$nameform.log
  Rename three._unsafe_rec.

An axiom of the program with the reserved name is rejected for its name.
The remedy is to rename it: a theorem of that name is rejected too.

  $ check 'x._unsafe_rec: the declaration has a reserved name.' <<END
  > axiom x._unsafe_rec : Nat
  > END
  exit 2
  x._unsafe_rec: the declaration has a reserved name.
  $ grep -o -F -e 'Rename x._unsafe_rec.' -e 'Prove the statement.' \
  >   proofform$module.log
  Rename x._unsafe_rec.

The declaration is rejected too where the search reaches it in another
module of the program. Here the first module declares the name and is
compiled with -lean-allow-unsafe-casts. Lean compiles the function three of
the second module from it.

  $ cat > Proofname.lean <<'END'
  > @[macro_inline] def three._unsafe_rec (n : Nat) : Nat := 5 + n * 0
  > END
  $ ocamlopt_lean -O3 -I _lean -c -lean-allow-unsafe-casts Proofname.lean \
  >   > proofname.log 2>&1
  $ { echo 'import Proofname'; cat proofprelude -; } > Proofnameuse.lean \
  >   <<'END'
  > def three (n : Nat) : Nat := 3 + n * 0
  > theorem three3 (n : Nat) : three n = 3 := by simp [three]
  > def g (n : Nat) (x : Shapes) : Paints :=
  >   match Nat.decEq (three n) 3 with
  >   | isTrue _ => .cons .red .nil
  >   | isFalse h => first (absurd (three3 n) h) (x, 0)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofnameuse.lean > proofnameuse.log 2>&1
  [2]
  $ grep -o -F 'depends on three._unsafe_rec, which has a reserved name.' \
  >   proofnameuse.log
  depends on three._unsafe_rec, which has a reserved name.

A module that is compiled with -lean-allow-unsafe-casts is not checked. A
module that uses it is: the search examines the declarations of the first
module that the second uses, and the declarations from which Lean compiles
their code. Here a partial function of the first module casts by sorry.
Lean compiles it from the definition repaint._unsafe_rec, which the
constant repaint does not name.

  $ cat proofprelude - > Proofloop.lean <<'END'
  > instance : Inhabited Paints := ⟨.cons .red .nil⟩
  > partial def repaint (n : Nat) (x : Shapes) : Paints :=
  >   if n = 0 then first sorry (x, 0) else repaint (n - 1) x
  > END
  $ ocamlopt_lean -O3 -I _lean -c -lean-allow-unsafe-casts Proofloop.lean \
  >   > proofloop.log 2>&1
  $ cat > Proofloopuse.lean <<'END'
  > import Proofloop
  > def main (args : List String) : IO Unit :=
  >   IO.println (repaint args.length shapes).index
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofloopuse.lean > proofloopuse.log 2>&1
  [2]
  $ grep -o -F 'depends on repaint._unsafe_rec, which uses `sorry`' \
  >   proofloopuse.log
  depends on repaint._unsafe_rec, which uses `sorry`

The program computes a constant with the attribute [init f] or
[builtin_init f] by running f when it starts. If the constant also has a
definition, a theorem about the definition can be false of the program, so
the constant is rejected. Here the definition is 3, the program computes 5,
and a branch that the theorem excludes runs. The message names the
initialiser and not the attribute. The initialize command declares an
opaque constant, of which no theorem states the value: the module of the
genuine proofs uses one.

  $ check 'on k, which has a definition and the initialiser five.' <<END
  > def five : IO Nat := pure 5; @[init five] def k : Nat := 3; \
  > theorem k3 : k = 3 := rfl; def g (x : Shapes) : Paints := \
  > match Nat.decEq k 3 with | isTrue _ => .cons .red .nil \
  > | isFalse h => first (absurd k3 h) (x, 0)
  > def five : IO Nat := pure 5; @[builtin_init five] def k : Nat := 3; \
  > theorem k3 : k = 3 := rfl; def g (x : Shapes) : Paints := \
  > match Nat.decEq k 3 with | isTrue _ => .cons .red .nil \
  > | isFalse h => first (absurd k3 h) (x, 0)
  > END
  exit 2
  on k, which has a definition and the initialiser five.
  exit 2
  on k, which has a definition and the initialiser five.
  $ initform=$module
  $ grep -o -F 'Declare the constant with `initialize`' \
  >   proofform$initform.log
  Declare the constant with `initialize`

Lean accepts the attribute on a declaration that is not a definition, such
as a constructor. A program that Lean builds does not run the initialiser
for a constructor. The exporter rejects the attribute there, and the
message does not state that the program runs the initialiser.

  $ check 'has the initialiser serve, and is neither a definition' <<END
  > def serve : IO Paint := pure .green; \
  > attribute [init serve] Paint.blue
  > END
  exit 2
  has the initialiser serve, and is neither a definition
  $ grep -o -F -e 'Remove the initialiser from Paint.blue.' \
  >   -e 'The program may compute' proofform$module.log
  Remove the initialiser from Paint.blue.

Lean's compiler replaces a constant by the other side of a csimp theorem,
so such a theorem is examined although nothing refers to it.

  $ cat > Proofcsimp.lean <<'END'
  > def slow (n : Nat) : Nat := n + 0
  > def quick (n : Nat) : Nat := n
  > @[csimp] theorem slow_eq_quick : @slow = @quick := sorry
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofcsimp.lean > proofcsimp.log 2>&1
  [2]
  $ grep -o -F 'slow_eq_quick, which uses `sorry`' proofcsimp.log
  slow_eq_quick, which uses `sorry`

The compiled file of a module does not record an attribute that is local.
A theorem whose statement has the form of a csimp theorem is therefore
examined with or without the attribute.

  $ cat > Proofcsimplocal.lean <<'END'
  > def slow (n : Nat) : Nat := n + 0
  > def quick (n : Nat) : Nat := n
  > theorem slow_eq_quick : @slow = @quick := sorry
  > attribute [local csimp] slow_eq_quick
  > def both (n : Nat) : Nat := slow n + slow n
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofcsimplocal.lean \
  >   > proofcsimplocal.log 2>&1
  [2]
  $ grep -o -F 'declaration slow_eq_quick: the declaration states that' \
  >   proofcsimplocal.log
  declaration slow_eq_quick: the declaration states that
  $ grep -o -F 'The declaration is therefore examined, and it uses `sorry`' \
  >   proofcsimplocal.log
  The declaration is therefore examined, and it uses `sorry`

Lean accepts the attribute on a definition with such a statement, as on a
theorem. The definition is examined although nothing uses it, and the
message gives the same reason.

  $ cat > Proofcsimpdef.lean <<'END'
  > def slow (n : Nat) : Nat := n + 0
  > def quick (n : Nat) : Nat := n
  > def slow_eq_quick : @slow = @quick := sorry
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofcsimpdef.lean > proofcsimpdef.log 2>&1
  [2]
  $ grep -o -F 'The declaration is therefore examined, and it uses `sorry`' \
  >   proofcsimpdef.log
  The declaration is therefore examined, and it uses `sorry`

A csimp theorem replaces a constant in the code of every module that
imports its module, also where the code names the constant only after
Lean's compiler has replaced a function of Lean's libraries by its value.
Here the theorem replaces Bool.decEq. The second module never names it: it
uses the instance of DecidableEq Bool. The first module is compiled with
-lean-allow-unsafe-casts, and the second is rejected.

  $ cat > Proofswap.lean <<'END'
  > def badDecEq (a b : Bool) : Decidable (a = b) := isTrue sorry
  > @[csimp] theorem decEq_bad : @Bool.decEq = @badDecEq := sorry
  > END
  $ ocamlopt_lean -O3 -I _lean -c -lean-allow-unsafe-casts Proofswap.lean \
  >   > proofswap.log 2>&1
  $ { echo 'import Proofswap'; cat proofprelude -; } > Proofswapuse.lean \
  >   <<'END'
  > def F : Bool → Type 1
  >   | true => Shapes
  >   | false => Paints
  > def conv (a b : Bool) (x : F a) : Option (F b) :=
  >   if h : a = b then some (h ▸ x) else none
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofswapuse.lean > proofswapuse.log 2>&1
  [2]
  $ grep -o -F 'decEq_bad: the declaration of the module Proofswap states' \
  >   proofswapuse.log
  decEq_bad: the declaration of the module Proofswap states

With -lean-allow-unsafe-casts, the modules compile as they did before the
rule.

  $ ocamlopt_lean -O3 -I _lean -c -lean-allow-unsafe-casts Proofform1.lean \
  >   Proofform3.lean Proofform14.lean Proofform$initform.lean \
  >   Proofform$nameform.lean Proofpartial.lean Proofconverted.lean \
  >   Proofcsimplocal.lean > allowed.log 2>&1

The same programs with genuine proofs are accepted, and print what the
program that Lean builds prints. The hypotheses are proofs by rfl, by a
theorem of Lean's libraries and by a theorem of the program. The first
module has partial functions, one of them with proofs that mention the
function itself.
It also has a csimp theorem that is proved.
It also has a constant that initialize declares.
The second module uses the first. It has a recursive function whose
proofs mention the function itself, an unsafe function with a proof from
its hypotheses, and a partial function that calls another one and casts
by a theorem.
It has a csimp theorem that is proved and has the attribute locally.
It has an unsafe function with a proof about a number that unsafe code
computes.

  $ cat > Proofparts.lean <<'END'
  > partial def steps (n : Nat) : Nat := if n < 2 then 0 else steps (n - 2) + 1
  > instance : Inhabited { m : Nat // m ≤ n } := ⟨⟨0, Nat.zero_le n⟩⟩
  > partial def halve (n : Nat) : { m : Nat // m ≤ n } :=
  >   if h : n < 2 then ⟨0, Nat.zero_le n⟩
  >   else
  >     let r := halve (n - 2)
  >     ⟨r.1 + 1, by have := r.2; omega⟩
  > def double (n : Nat) : Nat := n + n
  > def twice (n : Nat) : Nat := 2 * n
  > @[csimp] theorem double_eq_twice : @double = @twice := by
  >   funext n; simp only [double, twice]; omega
  > def five : IO Nat := pure 5
  > initialize k : Nat ← five
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofparts.lean > proofparts.log 2>&1
  $ { echo 'import Proofparts'; cat proofprelude -; } > Proofgenuine.lean \
  >   <<'END'
  > inductive Vec (α : Type) : Nat → Type 1 where
  >   | nil : Vec α 0
  >   | cons {n : Nat} : α → Vec α n → Vec α (n + 1)
  > def Vec.replicate (n : Nat) (x : α) : Vec α n :=
  >   match n with
  >   | 0 => .nil
  >   | n + 1 => .cons x (replicate n x)
  > def Vec.sum : Vec Nat n → Nat
  >   | .nil => 0
  >   | .cons x xs => x + xs.sum
  > theorem swapped (n m : Nat) : Vec Nat (n + m) = Vec Nat (m + n) := by
  >   rw [Nat.add_comm]
  > def viaLet (x : Vec Nat (2 + 3)) : Vec Nat (3 + 2) :=
  >   let f := fun h => cast h x
  >   f (swapped 2 3)
  > structure Proved (n m : Nat) where
  >   tag : Nat
  >   h : Vec Nat (n + m) = Vec Nat (m + n)
  > def proved : Proved 2 3 := ⟨1, swapped 2 3⟩
  > def convert {α β : Type 1} (h : α = β) (a : α) : β :=
  >   match β, h with
  >   | _, rfl => a
  > class Caster (α β : Type 1) where
  >   run : α = β → α → β
  > instance {α β : Type 1} : Caster α β := ⟨fun h a => h ▸ a⟩
  > instance (n m : Nat) : Decidable (Vec Nat (n + m) = Vec Nat (m + n)) :=
  >   .isTrue (swapped n m)
  > def checked (n : Nat) (x : Vec Nat (n + 3)) : Vec Nat (3 + n) :=
  >   if h : Vec Nat (n + 3) = Vec Nat (3 + n) then first h (x, 0)
  >   else Vec.replicate (3 + n) 0
  > def positive : Nat → { n : Nat // n > 0 }
  >   | 0 => ⟨1, by decide⟩
  >   | k + 1 => ⟨(positive k).1 + 1, Nat.add_pos_left (positive k).2 1⟩
  > def Shapes.index : Shapes → Nat
  >   | .cons s _ => s.ctorIdx
  > unsafe def addressImpl (xs : Array Nat) (i : Nat) (h : i < xs.size) :
  >     Nat :=
  >   xs[i]'(Nat.lt_of_lt_of_le h (Nat.le_refl _))
  >     + (ptrAddrUnsafe xs).toNat * 0
  > @[implemented_by addressImpl]
  > def address (xs : Array Nat) (i : Nat) (h : i < xs.size) : Nat := xs[i]
  > unsafe def addr (xs : Array Nat) : Nat := (ptrAddrUnsafe xs).toNat * 0
  > unsafe def firstImpl (xs : Array Nat) (h : 0 < xs.size) : Nat :=
  >   xs[addr xs % xs.size]'(Nat.mod_lt _ h)
  > @[implemented_by firstImpl]
  > def firstOf (xs : Array Nat) (h : 0 < xs.size) : Nat := xs[0]
  > instance : Inhabited (Vec Nat n) := ⟨Vec.replicate n 0⟩
  > partial def later (n : Nat) (x : Vec Nat (2 + 3)) : Vec Nat (3 + 2) :=
  >   if n = 0 then first (swapped 2 3) (x, steps 4) else later (n - 1) x
  > def slow (n : Nat) : Nat := n + 0
  > def quick (n : Nat) : Nat := n
  > theorem slow_eq_quick : @slow = @quick := rfl
  > attribute [local csimp] slow_eq_quick
  > def main (args : List String) : IO Unit := do
  >   let v : Vec Nat (2 + 3) := Vec.replicate 5 (args.length + 7)
  >   IO.println (first (swapped 2 3) (v, 0)).sum
  >   IO.println (viaLet v).sum
  >   IO.println (first proved.h (v, 0)).sum
  >   IO.println (convert (swapped 2 3) v).sum
  >   IO.println (Caster.run (swapped 2 3) v : Vec Nat (3 + 2)).sum
  >   IO.println (checked 2 v).sum
  >   IO.println (first rfl (shapes, 0)).index
  >   IO.println (positive 4).1
  >   IO.println (address #[4, 5, 6] 1 (by decide))
  >   IO.println (#[1, 2, 3].foldl (· + ·) args.length)
  >   IO.println (firstOf #[7, 8, 9] (by decide))
  >   IO.println (later 2 v).sum
  >   IO.println (halve 9).1
  >   IO.println (double 21)
  >   IO.println (slow 6)
  >   IO.println k
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofgenuine.lean > proofgenuine.log 2>&1
  $ ocamlopt_lean -O3 -I _lean Proofparts.cmx Proofgenuine.cmx \
  >   -o proofgenuine.exe
  $ ./proofgenuine.exe
  35
  35
  35
  35
  35
  35
  2
  5
  5
  6
  7
  35
  4
  42
  6
  5

Lean's libraries are trusted. Array.foldl, in the program above, is
implemented by an unsafe function that uses lcProof. Many declarations of
Lake depend on axioms that Lake declares. A module that uses one is
accepted. The exporter is run on the compiled files of its modules, which a
compilation leaves in the Lean directory, and exports this module alone. It
looks for lean on the path.

  $ case ${LEAN:-lean} in */*) PATH=$(dirname "$LEAN"):$PATH ;; esac
  $ cat > Proofslake.lean <<'END'
  > import Lake
  > def configs : Lake.FacetConfigMap := Lake.initFacetConfigs
  > END
  $ LEAN_PATH=_lean "${LEAN:-lean}" -o Proofslake.olean Proofslake.lean
  $ LEAN_PATH=_lean:. "${LEAN:-lean}" --run \
  >   ../../../../../lean/tools/LcnfExport.lean Proofslake Proofslake.lcnf
  $ grep -c 'decl "configs" root' Proofslake.lcnf
  1

bv_decide proves some goals by simplification alone. For any other goal it
calls a SAT solver, checks the answer by running compiled code, and
declares an axiom for that check, as native_decide does. It needs no
option. A proof with such an axiom is rejected, and the message names the
tactic. A proof without one is accepted.

  $ cat > Proofsbv.lean <<'END'
  > import Std.Tactic.BVDecide
  > theorem split (x y : BitVec 8) : (x &&& y) + (x ^^^ y) = x ||| y := by
  >   bv_decide
  > def witness (x : BitVec 8) :
  >     { y : BitVec 8 // ∀ z, (y &&& z) + (y ^^^ z) = y ||| z } :=
  >   ⟨x, split x⟩
  > END
  $ LEAN_PATH=_lean "${LEAN:-lean}" -o Proofsbv.olean Proofsbv.lean
  $ LEAN_PATH=_lean:. "${LEAN:-lean}" --run \
  >   ../../../../../lean/tools/LcnfExport.lean Proofsbv Proofsbv.lcnf \
  >   > proofsbv.log 2>&1
  [1]
  $ grep -o 'which `[a-z_]*` declares for a proof that it makes' proofsbv.log
  which `bv_decide` declares for a proof that it makes
  $ cat > Proofsbvsimp.lean <<'END'
  > import Std.Tactic.BVDecide
  > theorem clear (x : BitVec 8) : x &&& 0 = 0 := by bv_decide
  > def cleared (x : BitVec 8) : { y : BitVec 8 // y &&& 0 = 0 } :=
  >   ⟨x, clear x⟩
  > END
  $ LEAN_PATH=_lean "${LEAN:-lean}" -o Proofsbvsimp.olean Proofsbvsimp.lean
  $ LEAN_PATH=_lean:. "${LEAN:-lean}" --run \
  >   ../../../../../lean/tools/LcnfExport.lean Proofsbvsimp \
  >   Proofsbvsimp.lcnf
  $ grep -c 'decl "cleared" root' Proofsbvsimp.lcnf
  1

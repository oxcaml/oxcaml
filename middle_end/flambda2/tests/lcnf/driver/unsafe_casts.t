A declaration that casts a value between two types that OxCaml does not
represent in the same way is rejected, with a message that names the
declaration and the option that accepts the cast. The first two programs
cast a Shape to a Paint, and an array of the one to an array of the other,
and take the constructor index. The other forms are the ways in which Lean
changes the type of a value without a check:
- unsafeCast, also without its argument;
- a cast by a proof of equality that is an axiom, sorry or lcProof;
- a definition that only applies such a cast to its parameter;
- a declaration that a cast implements.
Lean itself rejects a cast between two unboxed scalars, so the
floating-point number is in an option. A parameter of a structure that is a
value can select the type of a field, so Entry true and Entry false differ.
A reference and a promise contain a pointer of an opaque type, and are
compared by the type of their contents.

An application of unsafeCast is also rejected if one of the two types is a
type variable or is computed from a value, so that their representations
cannot be compared. An index of an inductive type that is a value is
compared as a whole, so two different indices cannot be compared either.
Neither can two applications of a type that is a field of an opaque record,
to different arguments. A cast by a proof between two types that cannot be
compared is rejected if both types are closed. Lean generates such a cast
in the implementation of casesOn for a type with computed fields, which is
accepted. A declaration that the program writes in the same form is
rejected.

The proof of a cast is examined where a local function takes it as a
parameter and is applied: a fun written in front of its argument, also
under show or no_index, and a fun that a let or a have names. The check
copies such a function to the places where its name is applied. A
declaration that needs more than 10000 copies is rejected. A cast without
its proof that a let names is examined where the name is applied.

A cast whose types Lean cannot reduce within its limit on the depth of
recursion is rejected with a message that names the declaration and the two
types.

A cast is accepted if the two types have the same representation, as a
quotient and the type that it divides have, or if one of them is opaque.
The program then prints what the program that Lean builds prints.

  $ module=0
  $ different="does not represent these two types"
  $ unknown="OxCaml cannot check that it represents these two types"
  $ cat > castprelude <<'END'
  > inductive Shape where
  >   | dot | circle (r : Nat) | square | rect (w h : Nat)
  >   deriving Inhabited, TypeName
  > inductive Paint where | red | green | blue
  >   deriving Inhabited, TypeName
  > def shapes (n : Nat) : Array Shape :=
  >   #[.dot, .circle n, .square, .rect n (n + 1)]
  > def Pick : Bool → Type
  >   | true => Shape
  >   | false => Paint
  > structure Entry (mode : Bool) where
  >   item : Pick mode
  >   count : Nat
  > inductive HList : List Type → Type 1 where
  >   | nil : HList []
  >   | cons {α : Type} {αs : List Type} : α → HList αs → HList (α :: αs)
  > structure Store where
  >   Cell : Type → Type
  >   put : {α : Type} → α → Cell α
  >   get : {α : Type} → Cell α → α
  > opaque store : Store := { Cell := id, put := id, get := id }
  > axiom sameLists : HList [Shape] = HList [Paint]
  > axiom paintIsShape : Paint = Shape
  > @[implemented_by unsafeCast]
  > unsafe opaque reinterpret.{u, v} {α : Sort u} {β : Sort v} (a : α) : β
  > abbrev Key := Quot (@Eq Shape)
  > axiom keyIsPaint : Key = Paint
  > def coerce {α β : Type} (h : α = β) (a : α) : β := h ▸ a
  > def Selected (left : Bool) (α β : Type) : Type := if left then α else β
  > inductive Pair (left : Bool) : Type → Type 1 where
  >   | mk {α β : Type} (x : α) (y : β) : Pair left (Selected left α β)
  > def Content : Nat → Type
  >   | 2 => Shape
  >   | _ => Paint
  > inductive Packet : Type → Type 1 where
  >   | mk {n : Nat} (key : Fin n) (value : Content n) : Packet (Fin n)
  > axiom Grid : Type → Type
  > axiom transport.{u} {α β : Sort u} (h : α = β) (x : α) : β
  > @[csimp] axiom transport_eq : @transport = @cast
  > def coerceTo {α β : Type} (h : α = β) : α → β := cast h
  > def recast := @cast
  > def linkedImpl : Store := { Cell := id, put := id, get := id }
  > instance : Nonempty Store := ⟨linkedImpl⟩
  > @[implemented_by linkedImpl] opaque linked : Store
  > opaque packed : (T : Type) × T := ⟨Shape, .square⟩
  > abbrev SameLists : Prop := HList [Shape] = HList [Paint]
  > unsafe def forged : SameLists := forged
  > END
  $ cat castprelude - > Castvalue.lean <<'END'
  > unsafe def paintImpl (s : Shape) : Paint := unsafeCast s
  > @[implemented_by paintImpl] def paint (_s : Shape) : Paint := .red
  > def main (args : List String) : IO Unit :=
  >   IO.println ((shapes args.length).map fun s => (paint s).ctorIdx)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Castvalue.lean > castvalue.log 2>&1
  [2]
  $ grep -o -F 'paintImpl: unsafeCast changes the type of a value from Shape' \
  >   castvalue.log
  paintImpl: unsafeCast changes the type of a value from Shape
  $ grep -o -F -e "-lean-allow-unsafe-casts" castvalue.log
  -lean-allow-unsafe-casts
  $ cat castprelude - > Castarray.lean <<'END'
  > unsafe def indicesImpl (xs : Array Shape) : Array Nat :=
  >   (unsafeCast xs : Array Paint).map (·.ctorIdx)
  > @[implemented_by indicesImpl] def indices (xs : Array Shape) : Array Nat :=
  >   xs.map (·.ctorIdx)
  > def main (args : List String) : IO Unit :=
  >   IO.println (indices (shapes args.length))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Castarray.lean > castarray.log 2>&1
  [2]
  $ grep -o -F "from Array Shape to Array Paint. OxCaml $different" \
  >   castarray.log
  from Array Shape to Array Paint. OxCaml does not represent these two types
  $ while IFS= read -r form; do
  >   module=$((module + 1))
  >   { cat castprelude
  >     printf '%s\n' "$form" | awk '{ gsub(/; /, "\n"); print }'
  >   } > "Castform$module.lean"
  >   ocamlopt_lean -O3 -I _lean -c "Castform$module.lean" \
  >     > "castform$module.log" 2>&1
  >   echo "exit $?"
  >   grep -c -F -e "declaration g: " "castform$module.log"
  >   grep -o -F -e "$different" "castform$module.log"
  > done <<'END'
  > unsafe def g (x : Option Float) : Option UInt64 := unsafeCast x
  > unsafe def g (n : Nat) : UInt8 := unsafeCast n
  > unsafe def g : Shape → Paint := unsafeCast
  > unsafe def g (s : Shape) : Paint := cast lcProof s
  > axiom same : Shape = Paint; def g (s : Shape) : Paint := cast same s
  > axiom same : Shape = Paint; def g (s : Shape) : Paint := same ▸ s
  > def g (s : Shape) : Paint := Eq.mp sorry s
  > def g (p : Paint) : Shape := Eq.mpr sorry p
  > unsafe def g (x : Entry true) : Entry false := unsafeCast x
  > unsafe def g (x : IO.Ref Shape) : IO.Ref Paint := unsafeCast x
  > unsafe def g (x : IO.Promise Shape) : IO.Promise Paint := unsafeCast x
  > def g (s : Shape) : Paint := Eq.ndrec_symm (motive := id) s paintIsShape
  > def g (s : Shape) : Paint := coerce sorry s
  > def g (x : Key) : Paint := cast keyIsPaint x
  > unsafe def g (s : Shape) : Paint := reinterpret s
  > def g (s : Shape) : Paint := transport paintIsShape.symm s
  > def g (s : Shape) : Paint := coerceTo sorry s
  > def g (s : Shape) : Paint := recast sorry s
  > END
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  exit 2
  1
  does not represent these two types
  $ while IFS= read -r form; do
  >   module=$((module + 1))
  >   { cat castprelude
  >     printf '%s\n' "$form" | awk '{ gsub(/; /, "\n"); print }'
  >   } > "Castform$module.lean"
  >   ocamlopt_lean -O3 -I _lean -c "Castform$module.lean" \
  >     > "castform$module.log" 2>&1
  >   echo "exit $?"
  >   grep -c -F -e "declaration g: " "castform$module.log"
  >   grep -o -F -e "$unknown" "castform$module.log"
  > done <<END
  > unsafe def g {α β : Type} (a : α) : β := unsafeCast a
  > unsafe def g {α : Type} (xs : Array α) : Array Nat := unsafeCast xs
  > unsafe def g (x : Pick b) : Pick c := unsafeCast x
  > unsafe def g (x : Entry b) : Entry c := unsafeCast x
  > unsafe def g {α β : Type} (a : α) : β := reinterpret a
  > unsafe def g (f : (b : Bool) → Pick b) : (b : Bool) → Pick !b := \
  > unsafeCast f
  > unsafe def g (x : HList [Shape]) : HList [Paint] := unsafeCast x
  > def g (x : HList [Shape]) : HList [Paint] := cast sameLists x
  > unsafe def g (x : store.Cell Shape) : store.Cell Paint := unsafeCast x
  > def g {α β : Type} (a : α) : β := cast sorry a
  > unsafe def g (x : Pair true Paint) : Pair false Paint := unsafeCast x
  > unsafe def g (x : Packet (Fin 2)) : Packet (Fin 3) := unsafeCast x
  > unsafe def g (f : Type → Type) (x : f (Fin 0)) : f (Fin 1) := unsafeCast x
  > unsafe def g (x : Grid (Fin 5)) : Grid Nat := unsafeCast x
  > unsafe def g (x : store.Cell Shape) : Paint := unsafeCast x
  > unsafe def g (x : linked.Cell Shape) : Paint := unsafeCast x
  > unsafe def g (x : packed.1) : Paint := unsafeCast x
  > def g (x : HList [Shape]) : HList [Paint] := have h := sameLists; cast h x
  > def g (x : HList [Shape]) : HList [Paint] := \
  > have h : SameLists := sorry; h ▸ x
  > def g (x : HList [Shape]) : HList [Paint] := (fun h => cast h x) sameLists
  > unsafe def g (x : HList [Shape]) : HList [Paint] := cast forged x
  > def g (x : HList [Shape]) : HList [Paint] := \
  > let f := fun (h : SameLists) => cast h x; f sameLists
  > def g (x : HList [Shape]) : HList [Paint] := \
  > have f : SameLists → HList [Paint] := fun h => cast h x; f sameLists
  > def g (x : HList [Shape]) : HList [Paint] := \
  > (show SameLists → HList [Paint] from fun h => cast h x) sameLists
  > def g (x : HList [Shape]) : HList [Paint] := \
  > (no_index (fun (h : SameLists) => cast h x)) sameLists
  > def g (x : HList [Shape]) : HList [Paint] := \
  > let f := fun (h : SameLists) => cast h x; let f' := f; f' sameLists
  > def g (x : HList [Shape]) : HList [Paint] := \
  > let f := fun (k : SameLists → HList [Paint]) => k sameLists; \
  > f (fun h => cast h x)
  > def g (x : HList [Shape]) : HList [Paint] := \
  > let f := @cast (HList [Shape]) (HList [Paint]); f sameLists x
  > END
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  exit 2
  1
  OxCaml cannot check that it represents these two types
  $ cat castprelude - > Castlet.lean <<'END'
  > structure Wrap (f : Type → Type) where
  >   item : f Nat
  >   count : Nat
  > def ConstShape (_ : Type) : Type := Shape
  > def ConstPaint (_ : Type) : Type := Paint
  > axiom sameWraps : Wrap ConstShape = Wrap ConstPaint
  > def g (x : Wrap ConstShape) : Wrap ConstPaint :=
  >   let F : Type → Type := ConstPaint
  >   (cast (sameWraps : Wrap ConstShape = Wrap F) x : Wrap F)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Castlet.lean > castlet.log 2>&1
  [2]
  $ grep -o -F 'g: cast changes the type of a value from Wrap ConstShape to' \
  >   castlet.log
  g: cast changes the type of a value from Wrap ConstShape to
  $ {
  >   cat castprelude
  >   echo 'def c0 {α β : Type} (h : α = β) (a : α) : β := cast h a'
  >   for link in 1 2 3 4 5 6 7 8 9; do
  >     echo "def c$link {α β : Type} (h : α = β) (a : α) : β :=" \
  >       "c$((link - 1)) h a"
  >   done
  >   echo 'def g (s : Shape) : Paint := c9 sorry s'
  > } > Castchain.lean
  $ ocamlopt_lean -O3 -I _lean -c Castchain.lean > castchain.log 2>&1
  [2]
  $ grep -o -F 'g: c9 changes the type of a value from Shape to Paint' \
  >   castchain.log
  g: c9 changes the type of a value from Shape to Paint
  $ {
  >   cat castprelude
  >   echo 'def g (x : HList [Shape]) : HList [Paint] :='
  >   echo '  let f0 := fun (_ : Nat) (h : SameLists) => cast h x'
  >   for link in 1 2 3 4 5 6 7 8 9 10 11 12 13 14; do
  >     echo "  let f$link := fun (n : Nat) (h : SameLists) =>" \
  >       "(f$((link - 1)) (n + 1) h, f$((link - 1)) (n + 2) h).1"
  >   done
  >   echo '  f14 0 sameLists'
  > } > Castcopies.lean
  $ ocamlopt_lean -O3 -I _lean -c Castcopies.lean > castcopies.log 2>&1
  [2]
  $ grep -o -F 'g: the check of casts stops after 10000 copies' castcopies.log
  g: the check of casts stops after 10000 copies
  $ cat castprelude - > Castforged.lean <<'END'
  > inductive Shape._impl where
  >   | dot | circle (size r : Nat) | square | rect (size w h : Nat)
  > unsafe def Shape.casesOn._override.{u} {motive : Shape → Sort u} (t : Shape)
  >     (dot : motive .dot) (circle : (r : Nat) → motive (.circle r))
  >     (square : motive .square) (rect : (w h : Nat) → motive (.rect w h)) :
  >     motive t :=
  >   unsafeCast dot
  > attribute [implemented_by Shape.casesOn._override] Shape.casesOn
  > END
  $ ocamlopt_lean -O3 -I _lean -c Castforged.lean > castforged.log 2>&1
  [2]
  $ grep -o -F "$unknown" castforged.log
  OxCaml cannot check that it represents these two types
  $ cat > Castlimit.lean <<'END'
  > set_option maxRecDepth 100000
  > def count : Nat → Nat → Nat
  >   | 0, acc => acc + 1
  >   | n + 1, acc => count n (count n acc)
  > def Payload (n : Nat) : Type := if count n 0 = 0 then Nat else String
  > unsafe def g (x : Payload 12) : Nat := unsafeCast x
  > END
  $ ocamlopt_lean -O3 -I _lean -c Castlimit.lean > castlimit.log 2>&1
  [2]
  $ grep -o -F 'g: the check of casts cannot compare the types Payload 12 and' \
  >   castlimit.log
  g: the check of casts cannot compare the types Payload 12 and
  $ ocamlopt_lean -O3 -I _lean -c -lean-allow-unsafe-casts Castvalue.lean \
  >   > allowed.log 2>&1
  $ cat castprelude - > Castsafe.lean <<'END'
  > def Shape.name : Shape → String
  >   | .dot => "dot" | .circle r => s!"circle {r}" | .square => "square"
  >   | .rect w h => s!"rect {w} {h}"
  > /- A value stored at an opaque type and read at its own type, as the state
  > of an environment extension is. -/
  > opaque StatePointed : NonemptyType
  > def State : Type := StatePointed.type
  > instance : Nonempty State := StatePointed.property
  > unsafe def State.ofShapesImpl (s : Array Shape) : State := unsafeCast s
  > @[implemented_by State.ofShapesImpl]
  > opaque State.ofShapes : Array Shape → State
  > unsafe def State.shapesImpl (s : State) : Array Shape := unsafeCast s
  > @[implemented_by State.shapesImpl] opaque State.shapes : State → Array Shape
  > /- Two types with the same representation: a structure with one field and
  > that field, and two types that differ in a value. -/
  > structure Wrapped where
  >   shape : Shape
  > unsafe def unwrapImpl (ws : Array Wrapped) : Array Shape := unsafeCast ws
  > @[implemented_by unwrapImpl]
  > def unwrap (ws : Array Wrapped) : Array Shape := ws.map (·.shape)
  > axiom sameSize (n m : Nat) : n = m
  > def resize (m : Nat) (v : Vector Shape n) : Vector Shape m :=
  >   sameSize n m ▸ v
  > /- A structure with one field that is a dependent function, and that
  > function. -/
  > structure Reader where
  >   read : (b : Bool) → Pick b
  > unsafe def readsImpl (xs : Array Reader) : Array ((b : Bool) → Pick b) :=
  >   unsafeCast xs
  > /- A function that computes one type for two arguments, with a proof. -/
  > def sameResult (F : Type → Type) (h : F Nat = F String) (x : F Nat) :
  >     F String :=
  >   cast h x
  > /- A quotient is the value that it contains. -/
  > unsafe def keyShapeImpl (key : Key) : Shape := unsafeCast key
  > @[implemented_by keyShapeImpl] def keyShape (key : Key) : Shape :=
  >   Quot.lift id (fun _ _ h => h) key
  > /- A type with a computed field, which Lean implements by another type and
  > by casts between the two. -/
  > inductive Tree where
  >   | leaf
  >   | node (left : Tree) (label : Nat) (right : Tree)
  >   with
  >     @[computed_field] size : Tree → Nat
  >       | .leaf => 0
  >       | .node l _ r => l.size + r.size + 1
  > def Tree.ofList : List Nat → Tree
  >   | [] => .leaf
  >   | n :: ns => .node .leaf n (ofList ns)
  > def Tree.sum : Tree → Nat
  >   | .leaf => 0
  >   | .node l n r => l.sum + n + r.sum
  > /- A cast by a proof that depends on no axiom, between two types that the
  > check cannot compare: the proof shows that the two are one type. -/
  > inductive Vec (α : Type) : Nat → Type where
  >   | nil : Vec α 0
  >   | cons : α → Vec α n → Vec α (n + 1)
  > def Vec.replicate (n : Nat) (x : α) : Vec α n :=
  >   match n with
  >   | 0 => .nil
  >   | n + 1 => .cons x (replicate n x)
  > def Vec.sum : Vec Nat n → Nat
  >   | .nil => 0
  >   | .cons x xs => x + xs.sum
  > def Vec.swap (v : Vec α (n + m)) : Vec α (m + n) := Nat.add_comm n m ▸ v
  > def HList.first : HList (Nat :: αs) → Nat
  >   | .cons n _ => n
  > def normalise (xs : HList ([Nat] ++ [String])) : HList [Nat, String] :=
  >   cast (by rfl) xs
  > @[noinline] partial def settle (n : Nat) : Bool :=
  >   if n > 100 then settle (n - 100) else n % 2 == 0
  > def chosen : (b : Bool) → Pick b
  >   | true => Shape.square
  >   | false => Paint.blue
  > def Paint.name : Paint → String
  >   | .red => "red" | .green => "green" | .blue => "blue"
  > def settled : String :=
  >   match h : settle 3 with
  >   | true => Shape.name (h ▸ chosen (settle 3) : Pick true)
  >   | false => Paint.name (h ▸ chosen (settle 3) : Pick false)
  > /- The function `noConfusion` that Lean generates for a type rewrites along
  > a proof that names the type. The type gives no proof, although its
  > declaration depends on an axiom. -/
  > axiom Step : Nat → Nat
  > inductive Reach : Nat → Type where
  >   | start : Reach 0
  >   | next : Reach n → Reach (Step n)
  > /- Two types of arrays whose elements have the same representation. -/
  > unsafe def boundedImpl (xs : Array (Shape × Fin 5)) : Array (Shape × Nat) :=
  >   unsafeCast xs
  > /- A structure with one field and a type parameter that the field does not
  > mention is that field. -/
  > structure Metres where
  > structure Feet where
  > structure Length (unit : Type) where
  >   size : Float
  > unsafe def Length.toFloatImpl (x : Length Metres) : Float := unsafeCast x
  > @[implemented_by Length.toFloatImpl]
  > def Length.toFloat (x : Length Metres) : Float := x.size
  > unsafe def Length.inFeetImpl (x : Length Metres) : Length Feet :=
  >   unsafeCast x
  > @[implemented_by Length.inFeetImpl]
  > def Length.inFeet (x : Length Metres) : Length Feet := ⟨x.size⟩
  > /- A proof that a `have` names, and a hypothesis of a function that does
  > more than cast. -/
  > def Vec.renamed (v : Vec α (n + m)) : Vec α (m + n) :=
  >   have h : n + m = m + n := Nat.add_comm n m
  >   h ▸ v
  > def HList.counted (h : αs = βs) (xs : HList αs) : HList βs × Nat :=
  >   (h ▸ xs, 2)
  > /- A local function that takes the proof of a cast, named by a `let` and
  > by a `have`, and applied to a proof that depends on no axiom. -/
  > def Vec.turned (v : Vec α (n + m)) : Vec α (m + n) :=
  >   let turn := fun (h : n + m = m + n) => h ▸ v
  >   turn (Nat.add_comm n m)
  > def Vec.turnedBack (v : Vec α (m + n)) : Vec α (n + m) :=
  >   have turn : m + n = n + m → Vec α (n + m) := fun h => h ▸ v
  >   turn (Nat.add_comm m n)
  > /- A relation that is a test or a proposition. A type of functions whose
  > result is not known can be a type that Lean erases. -/
  > abbrev RelTable (executable : Bool) :=
  >   Σ n : Nat, Fin n → Fin n → if executable then Bool else Prop
  > def RelTable.asLogical {b : Bool} (h : b = false) (t : RelTable b) :
  >     RelTable false :=
  >   h ▸ t
  > def ltTable : RelTable false :=
  >   RelTable.asLogical rfl ⟨10, fun i j => i < j⟩
  > /- A family of types that is not written as a function is compared by its
  > results. -/
  > abbrev Bounded := Σ n : Nat, Fin n
  > abbrev Unbounded := Σ _n : Nat, Nat
  > unsafe def forgetImpl (xs : Array Bounded) : Array Unbounded :=
  >   unsafeCast xs
  > @[implemented_by forgetImpl]
  > def forget (xs : Array Bounded) : Array Unbounded :=
  >   xs.map fun x => ⟨x.fst, x.snd.val⟩
  > /- A map that stores its results in the array of its arguments, through
  > `NonScalar`. -/
  > @[specialize] unsafe def mapInPlaceAux {α β : Type} (f : α → β) (i : Nat)
  >     (xs : Array NonScalar) : Array NonScalar :=
  >   if i < xs.size then
  >     let x : NonScalar := xs[i]!
  >     let xs := xs.setIfInBounds i default
  >     mapInPlaceAux f (i + 1)
  >       (xs.setIfInBounds i (unsafeCast (f (unsafeCast x))))
  >   else xs
  > unsafe def mapInPlaceImpl {α β : Type} (f : α → β) (xs : Array α) :
  >     Array β :=
  >   unsafeCast (mapInPlaceAux f 0 (unsafeCast xs))
  > @[implemented_by mapInPlaceImpl]
  > def mapInPlace {α β : Type} (f : α → β) (xs : Array α) : Array β := xs.map f
  > def main (args : List String) : IO Unit := do
  >   let xs := shapes (args.length + 3)
  >   IO.println ((State.ofShapes xs).shapes.map (·.name))
  >   IO.println ((unwrap (xs.map Wrapped.mk)).map (·.ctorIdx))
  >   IO.println ((resize 4 xs.toVector).toArray.map (·.name))
  >   let dynamic := Dynamic.mk xs[1]!
  >   IO.println ((dynamic.get? Shape).map (·.name))
  >   IO.println ((dynamic.get? Paint).isSome)
  >   IO.println (mapInPlace Shape.name xs)
  >   IO.println (mapInPlace String.length (mapInPlace Shape.name xs))
  >   IO.println (keyShape (Quot.mk _ xs[3]!)).name
  >   IO.println (sameResult (fun _ => Nat) rfl 123)
  >   let t := Tree.ofList [1, 2, args.length + 3]
  >   IO.println s!"{t.size} {t.sum} {t.ctorIdx} {Tree.leaf.ctorIdx}"
  >   let v : Vec Nat (2 + 3) := Vec.replicate 5 7
  >   IO.println (v.swap : Vec Nat (3 + 2)).sum
  >   IO.println (normalise (.cons 17 (.cons "a" .nil))).first
  >   IO.println settled
  >   IO.println (Length.toFloat ⟨2.5⟩)
  >   IO.println (Length.inFeet ⟨1.5⟩).size
  >   IO.println (v.renamed : Vec Nat (3 + 2)).sum
  >   IO.println (HList.counted rfl (HList.cons 5 .nil)).1.first
  >   IO.println ltTable.fst
  >   IO.println ((forget #[⟨4, 3⟩, ⟨8, 2⟩]).map fun x => (x.fst, x.snd))
  >   IO.println (v.turned : Vec Nat (3 + 2)).sum
  >   IO.println ((v.turned : Vec Nat (3 + 2)).turnedBack : Vec Nat (2 + 3)).sum
  > END
  $ ocamlopt_lean -O3 -I _lean -c Castsafe.lean > castsafe.log 2>&1
  $ ocamlopt_lean -O3 -I _lean Castsafe.cmx -o castsafe.exe
  $ ./castsafe.exe
  #[dot, circle 3, square, rect 3 4]
  #[0, 1, 2, 3]
  #[dot, circle 3, square, rect 3 4]
  (some (circle 3))
  false
  #[dot, circle 3, square, rect 3 4]
  #[3, 8, 6, 8]
  rect 3 4
  123
  3 6 1 0
  35
  17
  blue
  2.500000
  1.500000
  35
  5
  10
  #[(4, 3), (8, 2)]
  35
  35

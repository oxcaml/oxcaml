An OxCaml type has a parameter for each parameter of a Lean type that is a
type, and for no other. A Lean type that has a parameter that is a value
or a family of types is therefore not declared, and its values are
Lean_value.t, whether or not the parameter occurs in its fields. OxCaml
code that builds a value of such a type, or reads its fields, is then ill
typed. It can only pass a Lean_value.t from one Lean function to another.
This also holds for a structure with one field at run time, which is not
the type of that field for the parameters given.

  $ cat > Valueparams.lean <<'END'
  > structure Choice (b : Bool) (α β : Type) where
  >   item : if b then α else β
  >   tag : String
  > 
  > def rightChoice {α β : Type} (x : β) : Choice false α β := ⟨x, "right"⟩
  > 
  > def getLeft {α β : Type} (x : Choice true α β) : α := x.item
  > 
  > inductive Kind where
  >   | num
  >   | text
  > 
  > def Kind.Payload : Kind → Type
  >   | .num => Nat
  >   | .text => String
  > 
  > structure Single (k : Kind) where
  >   payload : k.Payload
  > 
  > def single (n : Nat) : Single .num := ⟨n⟩
  > 
  > def Single.text (s : Single .text) : String := s.payload
  > 
  > structure Wrapped (b : Bool) (α : Type) where
  >   x : if b then α else Nat
  > 
  > def wrapped (n : Nat) : Wrapped false String := ⟨n⟩
  > 
  > def Wrapped.get {α : Type} (w : Wrapped true α) : α := w.x
  > 
  > inductive Tree (b : Bool) where
  >   | leaf (x : if b then Nat else String)
  >   | node (children : List (Tree b))
  > 
  > def tree : Tree true := .node [.leaf (1 : Nat)]
  > 
  > def Tree.text : Tree false → String
  >   | .leaf x => x
  >   | .node _ => "node"
  > 
  > structure Holder (b : Bool) where
  >   inner : Choice b Nat String
  >   count : Nat
  > 
  > def holder : Holder false := ⟨⟨"s", "t"⟩, 2⟩
  > 
  > def Holder.left (h : Holder true) : Nat := h.inner.item
  > 
  > structure Bounded (n : Nat) where
  >   val : Fin n
  >   name : String
  > 
  > def bounded : Bounded 5 := ⟨3, "three"⟩
  > 
  > def Bounded.get {n : Nat} (b : Bounded n) : Nat := b.val
  > 
  > structure Pool (n : Nat) where
  >   items : Array (Bounded n)
  >   tag : String
  > 
  > def pool : Pool 5 := ⟨#[bounded], "pool"⟩
  > 
  > inductive Rose (n : Nat) where
  >   | node (label : Fin n) (children : List (Rose n))
  > 
  > def rose : Rose 3 := .node 1 [.node 2 []]
  > 
  > abbrev Slot (b : Bool) : Type 1 := if b then Type else PUnit
  > 
  > structure Row (slots : (b : Bool) → Slot b) where
  >   item : slots true
  >   tag : String
  > 
  > structure Packet (ok : Bool) (α : Type) where
  >   Body : Prop → Type → Type
  >   payload : Body (ok = true) α
  >   tag : String
  > 
  > structure Store (n : Nat) (α : Type) where
  >   Data : Type → Type → Type
  >   seq : Data (Fin n) α
  >   tag : String
  > 
  > structure Boxed (ok : Bool) (α : Type) (Body : Prop → Type → Type) where
  >   payload : Body (ok = true) α
  >   label : String
  > 
  > structure Parcel (ok : Bool) (α : Type) where
  >   Body : Prop → Type → Type
  >   boxed : Boxed ok α Body
  >   tag : String
  > 
  > structure Envelope (ok : Bool) (α : Type) where
  >   Body : Prop → Type → Type
  >   custom : Bool
  >   payload : (if custom then Body else fun _ t => t) (ok = true) α
  >   tag : String
  > 
  > structure Tied (b : Bool) where
  >   T : Type
  >   h : T = if b then Nat else String
  >   x : T
  >   tag : String
  > 
  > def tied : Tied false := ⟨String, rfl, "five", "text"⟩
  > 
  > structure Shelf (α : Type) (F : Type → Type) where
  >   items : F α
  >   tag : String
  > 
  > def shelf : Shelf Nat Option := ⟨some 1, "shelf"⟩
  > 
  > structure Level (n : Nat) where
  >   name : String
  >   rank : Nat
  > 
  > def level : Level 2 := ⟨"second", 2⟩
  > END
  $ cat > valueparams_values.ml <<'END'
  > module V = Valueparams
  > 
  > let nat = Lean_types.Nat.of_int
  > 
  > let show = Lean_types.Nat.to_string
  > 
  > let erased = Lean_value.erased
  > 
  > let one = V.single (nat 1)
  > END
  $ cat valueparams_values.ml - > valueparams_client.ml <<'END'
  > 
  > let () =
  >   Lean_program.start ();
  >   print_endline
  >     (show (V.bounded_get (nat 5) (Lean_value.unchecked V.bounded)))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Valueparams.lean
  $ ocamlopt_lean -O3 -I _lean Valueparams.cmx valueparams_client.ml \
  >   -o valueparams.exe
  $ ./valueparams.exe
  3
  $ while IFS= read -r use; do
  >   { cat valueparams_values.ml; echo "let _ = $use"; } \
  >     > valueparams_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c valueparams_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' \
  >     -e 'Unbound record field' -e 'Unbound constructor' ill_typed.log
  > done <<'END'
  > V.right_choice erased erased (nat 1)
  > show one
  > V.single_text "text"
  > (V.wrapped_get erased (V.wrapped (nat 1)) : string)
  > V.bounded.name
  > V.pool.tag
  > V.Node (nat 1, [])
  > V.tied.tag
  > V.shelf.tag
  > { V.name = "first"; rank = nat 1 }
  > END
  V.right_choice erased erased (nat 1): exit 2
  but an expression was expected of type
  show one: exit 2
  but an expression was expected of type
  V.single_text "text": exit 2
  but an expression was expected of type
  (V.wrapped_get erased (V.wrapped (nat 1)) : string): exit 2
  but an expression was expected of type
  V.bounded.name: exit 2
  Unbound record field
  V.pool.tag: exit 2
  Unbound record field
  V.Node (nat 1, []): exit 2
  Unbound constructor
  V.tied.tag: exit 2
  Unbound record field
  V.shelf.tag: exit 2
  Unbound record field
  { V.name = "first"; rank = nat 1 }: exit 2
  Unbound record field
  $ for use in choice single wrapped tree holder row packet store boxed parcel \
  >   envelope bounded pool rose tied shelf level
  > do
  >   grep -E "^(type|and) ([^=]* )?$use( |\$)" _lean/Valueparams.mli
  > done
  [1]

OxCaml code may build a value of a Lean type only where every value that it
can build is a value of that type. A type that has a field that is a proof
or a type, a private constructor, or a field whose type has no OxCaml type,
is therefore abstract: OxCaml code obtains its values from Lean code. A
type whose parameters are not all types has no OxCaml type: a Fin is not
a number that OxCaml code can supply, and a decision of a proposition is
not a bool. A type without such parts is declared with its fields or
constructors, also where a field has an abstract type.

  $ cat > Invariants.lean <<'END'
  > structure Positive where
  >   val : Nat
  >   pos : 0 < val
  > 
  > def seven : Positive := ⟨7, by decide⟩
  > 
  > def Positive.pred (p : Positive) : Nat := p.val - 1
  > 
  > structure Table where
  >   cells : Array String
  >   full : cells.size = 4
  > 
  > def table : Table := ⟨#["a", "b", "c", "d"], rfl⟩
  > 
  > def Table.third (t : Table) : String :=
  >   t.cells[2]'(by have := t.full; omega)
  > 
  > def pick (i : Fin 3) : String := #["x", "y", "z"][i]
  > 
  > def last : Fin 3 := 2
  > 
  > structure Slot where
  >   index : Fin 3
  >   name : String
  > 
  > def slot : Slot := ⟨1, "slot"⟩
  > 
  > def Slot.label (s : Slot) : String := s.name ++ pick s.index
  > 
  > structure Dyn where
  >   T : Type
  >   item : T
  >   render : T → String
  > 
  > def number : Dyn := ⟨Nat, (5 : Nat), fun n => toString (n + 1)⟩
  > 
  > def text : Dyn := ⟨String, "five", fun s => s ++ "!"⟩
  > 
  > def Dyn.show (d : Dyn) : String := d.render d.item
  > 
  > structure Sealed where
  >   private mk ::
  >   level : Nat
  > 
  > def Sealed.ofNat (n : Nat) : Sealed := ⟨n % 3⟩
  > 
  > def Sealed.name (s : Sealed) : String := #["low", "mid", "high"][s.level]!
  > 
  > inductive Chain where
  >   | start
  >   | link (prev : Chain) (weight : Nat) (light : weight < 3)
  > 
  > def Chain.weights : Chain → List Nat
  >   | .start => []
  >   | .link prev weight _ => weight :: prev.weights
  > 
  > def chain : Chain := .link .start 2 (by decide)
  > 
  > structure Counted (α : Type) [BEq α] where
  >   seen : List α
  > 
  > def Counted.size {α : Type} [BEq α] (c : Counted α) : Nat := c.seen.length
  > 
  > def choose (n : Nat) [Decidable (n < 3)] : String :=
  >   if h : n < 3 then #["p", "q", "r"][n] else "none"
  > 
  > def chooseTwo : String := choose 2
  > 
  > structure Point where
  >   x : Nat
  >   y : Nat
  > 
  > def Point.sum (p : Point) : Nat := p.x + p.y
  > 
  > structure Named (α : Type) where
  >   name : String
  >   item : α
  > 
  > def named : Named Positive := ⟨"seven", seven⟩
  > 
  > def Named.pred (n : Named Positive) : Nat := n.item.pred
  > END
  $ cat > invariants_values.ml <<'END'
  > module I = Invariants
  > 
  > let nat = Lean_types.Nat.of_int
  > 
  > let show = Lean_types.Nat.to_string
  > 
  > let erased = Lean_value.erased
  > 
  > let strings = Lean_types.Array.of_list ["a"]
  > END
  $ cat invariants_values.ml - > invariants_client.ml <<'END'
  > 
  > let () =
  >   Lean_program.start ();
  >   print_endline (show (I.positive_pred I.seven));
  >   print_endline (I.table_third I.table);
  >   print_endline (I.pick (Lean_value.unchecked I.last));
  >   print_endline (I.slot_label I.slot);
  >   print_endline (I.dyn_show I.number);
  >   print_endline (I.sealed_name (I.sealed_of_nat (nat 7)));
  >   print_endline
  >     (String.concat " " (List.map show (I.chain_weights I.chain)));
  >   print_endline I.choose_two;
  >   print_endline (show (I.point_sum { I.x = nat 1; y = nat 2 }));
  >   print_endline (show (I.named_pred { I.named with name = "other" }))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Invariants.lean
  $ ocamlopt_lean -O3 -I _lean Invariants.cmx invariants_client.ml \
  >   -o invariants.exe
  $ ./invariants.exe
  6
  c
  z
  sloty
  6
  mid
  2
  r
  3
  6
  $ while IFS= read -r use; do
  >   { cat invariants_values.ml; echo "let _ = $use"; } \
  >     > invariants_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c invariants_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' \
  >     -e 'Unbound record field' -e 'Unbound constructor' ill_typed.log
  > done <<'END'
  > I.positive_pred (nat 0)
  > I.table_third strings
  > I.pick (nat 7)
  > I.slot_label { I.index = nat 7; name = "slot" }
  > I.dyn_show { I.number with render = I.text.render }
  > I.sealed_name (nat 7)
  > I.chain_weights (I.Link (I.Start, nat 7))
  > I.choose (nat 7) true
  > I.counted_size erased (Lean_value.unchecked_pure String.equal) ["a"; "b"]
  > I.named_pred { I.name = "zero"; item = nat 0 }
  > END
  I.positive_pred (nat 0): exit 2
  but an expression was expected of type
  I.table_third strings: exit 2
  but an expression was expected of type
  I.pick (nat 7): exit 2
  but an expression was expected of type
  I.slot_label { I.index = nat 7; name = "slot" }: exit 2
  Unbound record field
  I.dyn_show { I.number with render = I.text.render }: exit 2
  Unbound record field
  I.sealed_name (nat 7): exit 2
  but an expression was expected of type
  I.chain_weights (I.Link (I.Start, nat 7)): exit 2
  Unbound constructor
  I.choose (nat 7) true: exit 2
  but an expression was expected of type
  I.counted_size erased (Lean_value.unchecked_pure String.equal) ["a"; "b"]: exit 2
  but an expression was expected of type
  I.named_pred { I.name = "zero"; item = nat 0 }: exit 2
  but an expression was expected of type
  $ for use in positive table slot dyn sealed chain; do
  >   grep -q -x -E "(type|and) $use" _lean/Invariants.mli &&
  >     echo "$use is abstract"
  > done
  positive is abstract
  table is abstract
  slot is abstract
  dyn is abstract
  sealed is abstract
  chain is abstract

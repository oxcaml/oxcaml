A Lean type is the same OxCaml type in a field and in a value. A declared
type applied to the type of a pure function is Lean_value.t in both. OxCaml
code could otherwise read such a field and, through a Lean function that is
polymorphic in the argument of the declared type, give its value a function
that is not pure. The type that has the field is private, and it is
abstract where the application mentions one of its type parameters.

  $ cat > Fieldtypes.lean <<'END'
  > structure Slot (α : Type) where
  >   private mk ::
  >   item : α
  > structure Table where
  >   slot : Slot (Nat → Nat)
  >   title : String
  > def table : Table := ⟨⟨Nat.succ⟩, "counter"⟩
  > def current : Slot (Nat → Nat) := table.slot
  > def evaluate (s : Slot (Nat → Nat)) : Nat := s.item 41
  > def Slot.put {α : Type} (s : Slot α) (x : α) : Slot α :=
  >   { s with item := x }
  > inductive Entry where
  >   | empty
  >   | full (slot : Slot (Nat → Nat)) (title : String)
  > def entry : Entry := .full table.slot "entry"
  > structure Hooks (α : Type) where
  >   slot : Slot (α → Nat)
  >   item : α
  > structure Plain where
  >   slot : Slot Nat
  >   title : String
  > END
  $ cat > fieldtypes_values.ml <<'END'
  > module F = Fieldtypes
  > let show = Lean_types.Nat.to_string
  > let other n = n
  > END
  $ cat fieldtypes_values.ml - > fieldtypes_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   print_endline F.table.title;
  >   print_endline (show (F.evaluate (Lean_value.unchecked F.current)));
  >   print_endline (show (F.evaluate (Lean_value.unchecked F.table.slot)));
  >   match F.entry with
  >   | F.Full (slot, title) ->
  >     print_endline title;
  >     print_endline (show (F.evaluate (Lean_value.unchecked slot)))
  >   | F.Empty -> ()
  > END
  $ ocamlopt_lean -O3 -I _lean -c Fieldtypes.lean
  $ ocamlopt_lean -O3 -I _lean Fieldtypes.cmx fieldtypes_client.ml \
  >   -o fieldtypes.exe
  $ ./fieldtypes.exe
  counter
  42
  42
  entry
  42
  $ while IFS= read -r use; do
  >   { cat fieldtypes_values.ml; echo "let _ = $use"; } \
  >     > fieldtypes_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c fieldtypes_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' \
  >     -e 'Cannot create values of the private type' ill_typed.log
  > done <<'END'
  > F.slot_put Lean_value.erased F.table.slot other
  > F.evaluate F.table.slot
  > { F.table with title = "other" }
  > F.Full (F.table.slot, "other")
  > END
  F.slot_put Lean_value.erased F.table.slot other: exit 2
  but an expression was expected of type
  F.evaluate F.table.slot: exit 2
  but an expression was expected of type
  { F.table with title = "other" }: exit 2
  Cannot create values of the private type
  F.Full (F.table.slot, "other"): exit 2
  Cannot create values of the private type
  $ grep -x "  slot : Lean_value.t;" _lean/Fieldtypes.mli
    slot : Lean_value.t;
  $ grep -c -x -E "(type|and) 'a hooks" _lean/Fieldtypes.mli
  1
  $ grep -x "  slot : Lean_types.Nat.t slot;" _lean/Fieldtypes.mli
    slot : Lean_types.Nat.t slot;

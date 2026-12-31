A type argument that is a sort or a family of types has no OxCaml type:
Lean_value.erased in its place would be the argument for every sort and
family. An application that has such an argument is therefore Lean_value.t.
OxCaml code that passes a value of an abstract type applied to Unit where
Lean code expects it applied to Prop is then ill typed, as is a list of ()
or of erased values where Lean code expects a list of propositions. Where
OxCaml code supplies a value of such an application, the type is
Lean_value.unchecked, as for any value that has no OxCaml type.

  $ cat > Erasedargs.lean <<'END'
  > structure Cover (α : Type) where
  >   cases : List α
  >   complete : ∀ i : α, i ∈ cases
  > def singleton : Cover Unit := ⟨[()], by simp⟩
  > def both : Cover Prop := ⟨[True, False], by
  >   intro i
  >   by_cases h : i <;> simp [h]⟩
  > def enough (c : Cover Prop) : Bool := 2 ≤ c.cases.length
  > def Cover.size {α : Type} (c : Cover α) : Nat := c.cases.length
  > def kinds : List Prop := [True, False]
  > def countKinds (l : List Prop) : Nat := l.length
  > def units : List Unit := [(), ()]
  > def countUnits (l : List Unit) : Nat := l.length
  > def families : Array (Type → Type) := #[Option, List]
  > def tagged (n : Nat) : Type × String := (Nat, toString n)
  > END
  $ cat > erasedargs_values.ml <<'END'
  > module E = Erasedargs
  > let show = Lean_types.Nat.to_string
  > END
  $ cat erasedargs_values.ml - > erasedargs_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   Printf.printf "%b\n" (E.enough (Lean_value.unchecked E.both));
  >   print_endline (show (E.cover_size Lean_value.erased E.singleton));
  >   print_endline (show (E.count_kinds (Lean_value.unchecked E.kinds)));
  >   print_endline (show (E.count_units (() :: E.units)))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Erasedargs.lean
  $ ocamlopt_lean -O3 -I _lean Erasedargs.cmx erasedargs_client.ml \
  >   -o erasedargs.exe
  $ ./erasedargs.exe
  true
  1
  2
  3
  $ while IFS= read -r use; do
  >   { cat erasedargs_values.ml; echo "let _ = $use"; } \
  >     > erasedargs_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c erasedargs_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' ill_typed.log
  > done <<'END'
  > E.enough E.singleton
  > E.enough E.both
  > E.count_kinds E.units
  > E.count_kinds [(); ()]
  > E.count_kinds [Lean_value.erased]
  > E.count_units E.kinds
  > (E.families : Lean_value.erased Lean_types.Array.t)
  > (E.tagged (Lean_types.Nat.of_int 1) : Lean_value.erased * string)
  > END
  E.enough E.singleton: exit 2
  but an expression was expected of type
  E.enough E.both: exit 2
  but an expression was expected of type
  E.count_kinds E.units: exit 2
  but an expression was expected of type
  E.count_kinds [(); ()]: exit 2
  but an expression was expected of type
  E.count_kinds [Lean_value.erased]: exit 2
  but an expression was expected of type
  E.count_units E.kinds: exit 2
  but an expression was expected of type
  (E.families : Lean_value.erased Lean_types.Array.t): exit 2
  but an expression was expected of type
  (E.tagged (Lean_types.Nat.of_int 1) : Lean_value.erased * string): exit 2
  but an expression was expected of type
  $ for use in both kinds families; do
  >   grep -x "val $use : Lean_value.t" _lean/Erasedargs.mli
  > done
  val both : Lean_value.t
  val kinds : Lean_value.t
  val families : Lean_value.t
  $ grep -x "val enough : Lean_value.unchecked -> bool" _lean/Erasedargs.mli
  val enough : Lean_value.unchecked -> bool

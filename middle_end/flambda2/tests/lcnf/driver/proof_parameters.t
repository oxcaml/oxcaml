Compiled Lean code relies on the proofs that it takes, and OxCaml code has
no value to pass for them. A declaration that takes a proof therefore has
no value in the interface, also where the proof is an instance or relates
two type variables. OxCaml code calls a Lean function that checks the
condition instead. A function that takes a proof has the type
Lean_value.t where it is an argument. A structure that contains nothing
but a proof for the arguments given is a proof, and a type argument that
is a proposition is Lean_value.t, not Lean_value.erased.

  $ cat > Proofparams.lean <<'END'
  > def convert {α β : Type} (eq : α = β) (x : α) : β := eq ▸ x
  > 
  > def nth (xs : Array String) (i : Nat) (h : i < xs.size) : String := xs[i]
  > 
  > def nth? (xs : Array String) (i : Nat) : Option String :=
  >   if h : i < xs.size then some (nth xs i h) else none
  > 
  > def first (l : List Nat) (h : l ≠ []) : Nat := l.head h
  > 
  > def same {α : Type} [BEq α] [LawfulBEq α] (a b : α) : Bool := a == b
  > 
  > def atOne (f : (i : Nat) → i < 3 → String) : String := f 1 (by decide)
  > 
  > def keep {α : Type} (x : α) : α := x
  > 
  > def names : Array String := #["a", "b"]
  > 
  > structure Box (α : Sort u) where
  >   item : α
  > 
  > def impossible {β : Type} (b : Box False) : β := b.item.elim
  > 
  > def unbox (b : Box Nat) : Nat := b.item
  > 
  > def both (p : PProd Nat (1 = 2)) : Nat := p.fst
  > END
  $ cat > proofparams_values.ml <<'END'
  > module P = Proofparams
  > 
  > let nat = Lean_types.Nat.of_int
  > 
  > let erased = Lean_value.erased
  > 
  > let one _ _ = "one"
  > END
  $ cat proofparams_values.ml - > proofparams_client.ml <<'END'
  > 
  > let () =
  >   Lean_program.start ();
  >   print_endline (Option.value (P.nth_opt P.names (nat 1)) ~default:"none");
  >   print_endline (Option.value (P.nth_opt P.names (nat 7)) ~default:"none");
  >   print_endline (P.keep erased "kept");
  >   print_endline (Lean_types.Nat.to_string (P.unbox { P.item = nat 3 }))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Proofparams.lean
  $ ocamlopt_lean -O3 -I _lean Proofparams.cmx proofparams_client.ml \
  >   -o proofparams.exe
  $ ./proofparams.exe
  b
  none
  kept
  3
  $ while IFS= read -r use; do
  >   { cat proofparams_values.ml; echo "let _ = $use"; } \
  >     > proofparams_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c proofparams_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' -e 'Unbound value' \
  >     ill_typed.log
  > done <<'END'
  > (P.convert erased erased erased 5 : string)
  > P.nth P.names (nat 7) erased
  > P.first [] erased
  > P.same erased String.equal erased "a" "b"
  > P.at_one one
  > (P.impossible erased erased : string)
  > P.both { Init__Prelude.fst = nat 1; snd = erased }
  > END
  (P.convert erased erased erased 5 : string): exit 2
  Unbound value
  P.nth P.names (nat 7) erased: exit 2
  Unbound value
  P.first [] erased: exit 2
  Unbound value
  P.same erased String.equal erased "a" "b": exit 2
  Unbound value
  P.at_one one: exit 2
  but an expression was expected of type
  (P.impossible erased erased : string): exit 2
  Unbound value
  P.both { Init__Prelude.fst = nat 1; snd = erased }: exit 2
  but an expression was expected of type

The OxCaml type of a Lean type does not depend on the order in which the
structures that it names are examined. HA and HZ only differ in their
names. The first is examined after the structure of its field and the
second before it, and each had the type that its order gave: a value of one
was a Lean_value.t and the same value of the other a function. A second
module examines them in the other order, and its interface gave the
parameter of useHz2 another type than the first gives hz.

  $ cat > Order.lean <<'END'
  > structure AWriter (σ α : Type) where
  >   write : ST.Ref σ α → α → ST σ Unit
  > structure ZWriter (σ α : Type) where
  >   write : ST.Ref σ α → α → ST σ Unit
  > structure HA (α : Type) where
  >   w : AWriter IO.RealWorld α
  > structure HZ (α : Type) where
  >   w : ZWriter IO.RealWorld α
  > def ha : HA (Nat → Nat) := ⟨⟨fun r f => r.set f⟩⟩
  > def hz : HZ (Nat → Nat) := ⟨⟨fun r f => r.set f⟩⟩
  > def useHa (h : HA (Nat → Nat)) : BaseIO Nat := do
  >   let r ← IO.mkRef (· + 1)
  >   h.w.write r (· + 2)
  >   return (← r.get) 40
  > def useHz (h : HZ (Nat → Nat)) : BaseIO Nat := do
  >   let r ← IO.mkRef (· + 1)
  >   h.w.write r (· + 2)
  >   return (← r.get) 40
  > END
  $ cat > Orderuser.lean <<'END'
  > import Order
  > def first (w : ZWriter IO.RealWorld Nat) : BaseIO Nat := do
  >   let r ← IO.mkRef 0
  >   w.write r 5
  >   r.get
  > def useHa2 (h : HA (Nat → Nat)) : BaseIO Nat := useHa h
  > def useHz2 (h : HZ (Nat → Nat)) : BaseIO Nat := useHz h
  > END
  $ cat > order_client.ml <<'END'
  > let same (_ : 'a) (_ : 'a) = ()
  > let () = same Order.ha Order.hz
  > let () = same Order.use_ha Order.use_hz
  > let () = same Order.use_ha Orderuser.use_ha2
  > let () = same Order.use_hz Orderuser.use_hz2
  > END
  $ ocamlopt_lean -O3 -I _lean -c Order.lean
  $ ocamlopt_lean -O3 -I _lean -c Orderuser.lean
  $ ocamlopt_lean -O3 -I _lean -c order_client.ml

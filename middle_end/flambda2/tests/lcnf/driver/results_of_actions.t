Lean represents the result of an action, ST.Out σ α, as it represents α: the
token in it is never stored. The interface gave it the type of α wherever
it occurred, and EST.Out ε σ α the type of a result for every state. With
the field f : ST.Internal.Void IO.RealWorld → α in W α, that field is an
action of BaseIO in W (ST.Out IO.RealWorld Nat) and a pure function of the
token in W Nat, and the two were one OxCaml type. OxCaml code then passed a
structure that holds a counter where Lean code calls the field twice with
one token, and Lean code read outside an array. The same held for
W (EST.Out String IO.RealWorld Nat) and W (EST.Out String Unit Nat). The
result of an action now has the type of its value only as the result of a
function that takes the token of the same state, which is how an action
returns it. Anywhere else it is a Lean_value.t, and OxCaml code names the
conversion to pass it on.

  $ cat > Outbox.lean <<'END'
  > open ST.Internal in
  > abbrev Tok := Void IO.RealWorld
  > structure W (α : Type) where
  >   f : Tok → α
  >   tag : Nat
  > def counter : BaseIO (W (ST.Out IO.RealWorld Nat)) := do
  >   let r ← IO.mkRef 0
  >   let act : BaseIO Nat := r.modifyGet fun n => (n, n + 1000000)
  >   return ⟨act, 0⟩
  > def constant : W Nat := ⟨fun _ => 1, 0⟩
  > @[noinline] def pick (c : W Nat) (w : Tok) (xs : Array String)
  >     (h : c.f w < xs.size) : String := xs[c.f w]
  > def lookup (c : W Nat) (xs : Array String) : BaseIO String := fun w =>
  >   if h : c.f w < xs.size then ⟨pick c w xs h, w⟩ else ⟨"none", w⟩
  > def step (c : W (ST.Out IO.RealWorld Nat)) : BaseIO Nat := c.f
  > def names : Array String := #["a", "b", "c", "d"]
  > def ecounter : BaseIO (W (EST.Out String IO.RealWorld Nat)) := do
  >   let r ← IO.mkRef 0
  >   let act : EIO String Nat := r.modifyGet fun n => (n, n + 1000000)
  >   return ⟨act, 0⟩
  > def value : EST.Out String Unit Nat → Nat
  >   | .ok n _ => n
  >   | .error _ _ => 0
  > def econstant : W (EST.Out String Unit Nat) :=
  >   ⟨fun _ => .ok 1 (ST.Internal.Void.mk ()), 0⟩
  > @[noinline] def epick (c : W (EST.Out String Unit Nat)) (w : Tok)
  >     (xs : Array String) (h : value (c.f w) < xs.size) : String :=
  >   xs[value (c.f w)]
  > def elookup (c : W (EST.Out String Unit Nat)) (xs : Array String) :
  >     BaseIO String := fun w =>
  >   if h : value (c.f w) < xs.size then ⟨epick c w xs h, w⟩ else ⟨"none", w⟩
  > def estep (c : W (EST.Out String IO.RealWorld Nat)) : EIO String Nat := c.f
  > def estepOr (c : W (EST.Out String IO.RealWorld Nat)) : BaseIO Nat := do
  >   match ← (estep c).toBaseIO with
  >   | .ok n => pure n
  >   | .error _ => pure 7
  > def main : IO Unit := do
  >   IO.println (← lookup constant names)
  >   IO.println (← elookup econstant names)
  >   let c ← counter
  >   IO.println (← step c)
  >   IO.println (← step c)
  >   let c ← ecounter
  >   IO.println (← estepOr c)
  >   IO.println (← estepOr c)
  > END
  $ cat > outbox_values.ml <<'END'
  > module B = Outbox
  > let token = Lean_value.token
  > END
  $ cat outbox_values.ml - > outbox_client.ml <<'END'
  > let unchecked = Lean_value.unchecked
  > let show n = print_endline (Lean_types.Nat.to_string n)
  > let () =
  >   Lean_program.start ();
  >   print_endline (B.lookup B.constant B.names token);
  >   print_endline (B.elookup (unchecked B.econstant) B.names token);
  >   let c = unchecked (B.counter token) in
  >   show (B.step c token);
  >   show (B.step c token);
  >   let c = unchecked (B.ecounter token) in
  >   (match B.estep c token with Ok n -> show n | Error e -> print_endline e);
  >   show (B.estep_or c token)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Outbox.lean
  $ ocamlopt_lean -O3 -I _lean Outbox.cmx -o outbox.exe
  $ ./outbox.exe
  b
  b
  0
  1000000
  0
  1000000
  $ ocamlopt_lean -O3 -I _lean Outbox.cmx outbox_client.ml -o outbox_client.exe
  $ ./outbox_client.exe
  b
  b
  0
  1000000
  0
  1000000
  $ while IFS= read -r use; do
  >   { cat outbox_values.ml; echo "let _ = $use"; } > outbox_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c outbox_ill_typed.ml > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' ill_typed.log
  > done <<'END'
  > B.lookup (B.counter token) B.names token
  > B.elookup (B.ecounter token) B.names token
  > B.lookup B.econstant B.names token
  > B.elookup B.constant B.names token
  > B.step (B.counter token) token
  > B.estep (B.ecounter token) token
  > END
  B.lookup (B.counter token) B.names token: exit 2
  but an expression was expected of type
  B.elookup (B.ecounter token) B.names token: exit 2
  but an expression was expected of type
  B.lookup B.econstant B.names token: exit 2
  but an expression was expected of type
  B.elookup B.constant B.names token: exit 2
  but an expression was expected of type
  B.step (B.counter token) token: exit 2
  but an expression was expected of type
  B.estep (B.ecounter token) token: exit 2
  but an expression was expected of type
  $ grep -v -e '^$' -e '^(\*' _lean/Outbox.mli
  type 'a w = private {
    f : Lean_value.erased -> 'a;
    tag : Lean_types.Nat.t;
  }
  val constant : Lean_types.Nat.t w
  val counter : Lean_value.token -> Lean_value.t
  val econstant : Lean_value.t
  val ecounter : Lean_value.token -> Lean_value.t
  val elookup :
    Lean_value.unchecked ->
    string Lean_types.Array.t ->
    Lean_value.token ->
    string
  val value : Lean_value.unchecked -> Lean_types.Nat.t
  val estep :
    Lean_value.unchecked ->
    Lean_value.token ->
    (Lean_types.Nat.t, string) result
  val estep_or : Lean_value.unchecked -> Lean_value.token -> Lean_types.Nat.t
  val lookup :
    Lean_types.Nat.t w ->
    string Lean_types.Array.t ->
    Lean_value.token ->
    string
  val main : Lean_value.token -> (unit, Init__System__IOError.io_error) result
  val step : Lean_value.unchecked -> Lean_value.token -> Lean_types.Nat.t
  val names : string Lean_types.Array.t

The result of an action is a Lean_value.t as the argument of a type that
another module declares, through an abbreviation, for a state other than
that of IO, in an option, an array, a pair and an Except, in a field, as a
parameter, as the result of a function that takes no token or the token of
another state, and as the value of an action. A structure with one field,
V, is the type of its field, which is a pure function that returns a
Lean_value.t for such an argument. An action of IO, BaseIO or EIO, and one
of ST for another state, return the type of their value.

  $ cat > Outuse.lean <<'END'
  > import Outbox
  > abbrev Out (α : Type) := ST.Out IO.RealWorld α
  > def counterElsewhere : BaseIO (W (ST.Out IO.RealWorld Nat)) := counter
  > def throughAbbrev (c : W (Out Nat)) : Nat := c.tag
  > def otherState (c : W (ST.Out Unit Nat)) : Nat := c.tag
  > def inOption (_ : Option (ST.Out IO.RealWorld Nat)) : Nat := 0
  > def inArray : Array (ST.Out IO.RealWorld Nat) := #[]
  > def inPair (x : ST.Out IO.RealWorld Nat × Nat) : Nat := x.2
  > def inExcept (_ : Except String (EST.Out String IO.RealWorld Nat)) : Nat :=
  >   0
  > structure Held where
  >   out : ST.Out IO.RealWorld Nat
  >   tag : Nat
  > structure Only (α : Type) where
  >   out : ST.Out IO.RealWorld α
  > def held (h : Held) : Nat := h.tag
  > def only (o : Only Nat) : Nat := o.out.val
  > def alone (x : ST.Out IO.RealWorld Nat) : Nat := x.val
  > def noToken (n : Nat) : ST.Out Unit Nat := ⟨n, ST.Internal.Void.mk ()⟩
  > def otherToken (_ : Tok) : ST.Out Unit Nat := ⟨0, ST.Internal.Void.mk ()⟩
  > def afterToken (_ : Tok) (n : Nat) : ST.Out Unit Nat :=
  >   ⟨n, ST.Internal.Void.mk ()⟩
  > def nested : BaseIO (ST.Out IO.RealWorld Nat) := fun w => ⟨⟨1, w⟩, w⟩
  > structure V (α : Type) where
  >   f : Tok → α
  > def vcounter : BaseIO (V (ST.Out IO.RealWorld Nat)) := do
  >   return ⟨(← counter).f⟩
  > def vlookup (c : V Nat) (xs : Array String) : BaseIO String :=
  >   lookup ⟨c.f, 0⟩ xs
  > def polymorphic {α : Type} (x : α) : BaseIO (W (ST.Out IO.RealWorld α)) :=
  >   pure ⟨(pure x : BaseIO α), 0⟩
  > def action : BaseIO Nat := pure 1
  > def actionOfEIO : EIO String Nat := pure 1
  > def actionOfExcept : BaseIO (Except String Nat) := pure (.ok 1)
  > def actionOfST : ST Unit Nat := pure 3
  > def actionOfAnyState {σ : Type} (n : Nat) : ST σ Nat := pure n
  > def actionOfAnyEST {σ : Type} (n : Nat) : EST String σ Nat := pure n
  > END
  $ ocamlopt_lean -O3 -I _lean -c Outuse.lean
  $ cat > outuse_ill_typed.ml <<'END'
  > let token = Lean_value.token
  > let _ = Outuse.vlookup (Outuse.vcounter token) Outbox.names token
  > END
  $ ocamlopt_lean -O3 -I _lean -c outuse_ill_typed.ml > ill_typed.log 2>&1
  [2]
  $ grep -o -e 'but an expression was expected of type' ill_typed.log
  but an expression was expected of type
  $ grep -v -e '^$' -e '^(\*' _lean/Outuse.mli
  type held
  and 'a only
  and 'a v = private {
    f : Lean_value.erased -> 'a;
  } [@@unboxed]
  val action : Lean_value.token -> Lean_types.Nat.t
  val action_of_any_est :
    Lean_value.erased ->
    Lean_types.Nat.t ->
    Lean_value.unchecked ->
    (Lean_types.Nat.t, string) result
  val action_of_any_state :
    Lean_value.erased ->
    Lean_types.Nat.t ->
    Lean_value.unchecked ->
    Lean_types.Nat.t
  val action_of_eio : Lean_value.token -> (Lean_types.Nat.t, string) result
  val action_of_except :
    Lean_value.token ->
    (string, Lean_types.Nat.t) Init__Prelude.except
  val action_of_st : Lean_value.unchecked -> Lean_types.Nat.t
  val after_token : Lean_value.erased -> Lean_types.Nat.t -> Lean_value.t
  val alone : Lean_value.unchecked -> Lean_types.Nat.t
  val counter_elsewhere : Lean_value.token -> Lean_value.t
  val held : held -> Lean_types.Nat.t
  val in_array : Lean_value.t Lean_types.Array.t
  val in_except : Lean_value.unchecked -> Lean_types.Nat.t
  val in_option : Lean_value.unchecked option -> Lean_types.Nat.t
  val in_pair : Lean_value.unchecked * Lean_types.Nat.t -> Lean_types.Nat.t
  val nested : Lean_value.token -> Lean_value.t
  val no_token : Lean_types.Nat.t -> Lean_value.t
  val only : Lean_types.Nat.t only -> Lean_types.Nat.t
  val other_state : Lean_value.unchecked -> Lean_types.Nat.t
  val other_token : Lean_value.erased -> Lean_value.t
  val polymorphic :
    Lean_value.erased ->
    Lean_value.unchecked ->
    Lean_value.token ->
    Lean_value.t
  val through_abbrev : Lean_value.unchecked -> Lean_types.Nat.t
  val vcounter : Lean_value.token -> Lean_value.erased -> Lean_value.t
  val vlookup :
    (Lean_value.erased -> Lean_types.Nat.t) Lean_value.unchecked_pure ->
    string Lean_types.Array.t ->
    Lean_value.token ->
    string

A value that is a type, a proposition or a family of types is erased at run
time, and a function that returns one is a family, which is erased too. An
action that returns such a value is not: BaseIO Prop can have effects. The
interface took the result of such an action for the result of a family, so
the action was a Lean_value.erased, and so were a function that returns
such an action and an action that returns a family. OxCaml code received
the action at that type, as the argument of a function that it supplies,
and passed it where Lean code applies a family: the field make below. Lean
code then ran the action, and passthrough returned 15 where Lean returns 5.
The result of such an action is now a Lean_value.t, so the action is a
function of the token, and a value of type Lean_value.erased is only ever
a type or a family.

  $ cat > Effects.lean <<'END'
  > @[noinline] def through {α : Type} {β : Type 1} (g : β → Nat)
  >     (f : α → β) (a : α) : Nat := g (f a)
  > structure Maker where
  >   make : (Nat → Type) → Nat → Nat
  >   name : String
  > def maker : Maker := ⟨through (fun _ => 5), "maker"⟩
  > @[noinline] def passthrough (a : BaseIO Prop → Nat) : BaseIO Nat := do
  >   let r ← IO.mkRef 0
  >   let act : BaseIO Prop := do
  >     r.set 10
  >     return True
  >   let n := a act
  >   return n + (← r.get)
  > @[noinline] def passFunction (a : (Nat → BaseIO Prop) → Nat) :
  >     BaseIO Nat := do
  >   let r ← IO.mkRef 0
  >   let act (k : Nat) : BaseIO Prop := do
  >     r.set k
  >     return True
  >   let n := a act
  >   return n + (← r.get)
  > @[noinline] def passFamily (a : BaseIO (Nat → Prop) → Nat) :
  >     BaseIO Nat := do
  >   let r ← IO.mkRef 0
  >   let act : BaseIO (Nat → Prop) := do
  >     r.set 10
  >     return fun _ => True
  >   let n := a act
  >   return n + (← r.get)
  > def holds (act : BaseIO Prop) : BaseIO Nat := do
  >   let _ ← act
  >   return 1
  > def main : IO Unit := do
  >   IO.println (← passthrough (fun _ => maker.make (fun _ => Nat) 0))
  >   IO.println (← passFunction (fun _ => maker.make (fun _ => Nat) 0))
  >   IO.println (← passFamily (fun _ => maker.make (fun _ => Nat) 0))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Effects.lean
  $ ocamlopt_lean -O3 -I _lean Effects.cmx -o effects.exe
  $ ./effects.exe
  5
  5
  5
  $ LEAN_PATH=_lean "${LEAN:-lean}" --run Effects.lean
  5
  5
  5

A client whose functions pass Lean_value.erased for the family prints the
same.

  $ cat > effects_values.ml <<'END'
  > module E = Effects
  > let token = Lean_value.token
  > let pure = Lean_value.unchecked_pure
  > let show n = print_endline (Lean_types.Nat.to_string n)
  > let use family = E.maker.make family (Lean_types.Nat.of_int 0)
  > END
  $ cat effects_values.ml - > effects_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   show (E.passthrough (pure (fun _ -> use Lean_value.erased)) token);
  >   show (E.pass_function (pure (fun _ -> use Lean_value.erased)) token);
  >   show (E.pass_family (pure (fun _ -> use Lean_value.erased)) token)
  > END
  $ ocamlopt_lean -O3 -I _lean Effects.cmx effects_client.ml \
  >   -o effects_client.exe
  $ ./effects_client.exe
  5
  5
  5

The type checker rejects the clients that pass the argument of their
function on as the family: the action, the function that returns the
action, and the action that returns a family.

  $ while IFS= read -r use; do
  >   { cat effects_values.ml; echo "let _ = $use"; } > effects_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c effects_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' ill_typed.log
  > done <<'END'
  > E.passthrough (pure use) token
  > E.pass_function (pure use) token
  > E.pass_family (pure use) token
  > END
  E.passthrough (pure use) token: exit 2
  but an expression was expected of type
  E.pass_function (pure use) token: exit 2
  but an expression was expected of type
  E.pass_family (pure use) token: exit 2
  but an expression was expected of type
  $ grep -v -e '^$' -e '^(\*' -e '^type' -e '^  make' -e '^  name' \
  >   -e '^}' _lean/Effects.mli
  val holds :
    (Lean_value.token -> Lean_value.unchecked) Lean_value.action0 ->
    Lean_value.token ->
    Lean_types.Nat.t
  val main : Lean_value.token -> (unit, Init__System__IOError.io_error) result
  val pass_family :
    ((Lean_value.token -> Lean_value.t) -> Lean_types.Nat.t) Lean_value.unchecked_pure ->
    Lean_value.token ->
    Lean_types.Nat.t
  val pass_function :
    ((Lean_types.Nat.t -> Lean_value.token -> Lean_value.t) -> Lean_types.Nat.t) Lean_value.unchecked_pure ->
    Lean_value.token ->
    Lean_types.Nat.t
  val passthrough :
    ((Lean_value.token -> Lean_value.t) -> Lean_types.Nat.t) Lean_value.unchecked_pure ->
    Lean_value.token ->
    Lean_types.Nat.t
  val maker : maker
  val through :
    Lean_value.erased ->
    Lean_value.erased ->
    ('b -> Lean_types.Nat.t) Lean_value.unchecked_pure ->
    ('a -> 'b) Lean_value.unchecked_pure ->
    'a ->
    Lean_types.Nat.t

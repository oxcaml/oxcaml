In an interface, unit is Lean's Unit and nothing else. The token of the
state of IO, which is the last parameter of an action, and a parameter that
is a type or a family of types were unit as well. They are not the same at
run time. A Unit is (). The token that compiled Lean code passes when it
runs an action through a closure, and every other erased value that it
creates, is a closure that returns itself when applied. The types then let
such a value reach Lean code that takes it for a Unit, and let OxCaml code
pass () where Lean code applies the value. The token now has the type
Lean_value.token, and a type or a family the type Lean_value.erased. OxCaml
code passes the value of the same name for each. The three programs below
gave a wrong answer or a fault with a client that names no conversion.

The first program has a function send r of type Unit → BaseIO Nat, which
stores its Unit in a list, and a function deliver that runs a BaseIO (BaseIO
Nat). Both types were unit -> unit -> Nat.t. A client passed send r to
deliver, which ran it with the token, and the list then held a closure: it
had one element and did not contain ().

  $ cat > Mail.lean <<'END'
  > abbrev Inbox := IO.Ref (List Unit)
  > def fresh : BaseIO Inbox := IO.mkRef []
  > def messages (r : Inbox) : BaseIO (List Unit) := r.get
  > @[noinline] def send (r : Inbox) (u : Unit) : BaseIO Nat := do
  >   r.modify (fun l => u :: l)
  >   return (← messages r).length
  > structure Sender (α : Type) where
  >   send : Unit → α
  > def sender (r : Inbox) : Sender (BaseIO Nat) := ⟨send r⟩
  > @[noinline] def deliver (mk : BaseIO (BaseIO Nat)) : BaseIO Nat := do
  >   let act ← mk
  >   act
  > def main : IO Unit := do
  >   let r ← fresh
  >   IO.println (← deliver (pure ((sender r).send ())))
  >   IO.println ((← messages r).contains ())
  > END
  $ ocamlopt_lean -O3 -I _lean -c Mail.lean
  $ ocamlopt_lean -O3 -I _lean Mail.cmx -o mail.exe
  $ ./mail.exe
  1
  true

Lean itself prints the same.

  $ LEAN_PATH=_lean "${LEAN:-lean}" --run Mail.lean
  1
  true

The client that is well typed writes the outer action, which ignores its
token and passes a Unit to send. It prints the same.

  $ cat > mail_values.ml <<'END'
  > module M = Mail
  > let token = Lean_value.token
  > let check make =
  >   let r = M.fresh token in
  >   let n = M.deliver (make r) token in
  >   print_endline (Lean_types.Nat.to_string n);
  >   print_endline (string_of_bool (List.mem () (M.messages r token)))
  > END
  $ cat mail_values.ml - > mail_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   check (fun r _ -> M.send r ())
  > END
  $ ocamlopt_lean -O3 -I _lean Mail.cmx mail_client.ml -o mail_client.exe
  $ ./mail_client.exe
  1
  true

The type checker rejects the two clients that gave the wrong answer, which
pass send r, or the structure that holds it, as the action. It also rejects
an action that takes its token for a Unit.

  $ ill_typed () {
  >   while IFS= read -r use; do
  >     { cat "$1"; echo "let _ = $use"; } > ill_typed.ml
  >     ocamlopt_lean -O3 -I _lean -c ill_typed.ml > ill_typed.log 2>&1
  >     echo "$use: exit $?"
  >     grep -o -e 'but an expression was expected of type' \
  >       -e 'but a pattern was expected which matches values of type' \
  >       ill_typed.log
  >   done
  > }
  $ ill_typed mail_values.ml <<'END'
  > check M.send
  > check M.sender
  > check (fun r () -> M.send r ())
  > END
  check M.send: exit 2
  but an expression was expected of type
  check M.sender: exit 2
  but an expression was expected of type
  check (fun r () -> M.send r ()): exit 2
  but a pattern was expected which matches values of type
  $ grep -A 3 -x -e 'val deliver :' _lean/Mail.mli
  val deliver :
    (Lean_value.token -> Lean_value.token -> Lean_types.Nat.t) ->
    Lean_value.token ->
    Lean_types.Nat.t
  $ grep -A 4 -x -e 'val send :' _lean/Mail.mli
  val send :
    (Lean_types.Real_world.t, unit list) Init__System__ST.st_ref ->
    unit ->
    Lean_value.token ->
    Lean_types.Nat.t

The second program has a plan whose job returns the token, and a plan whose
job returns a Unit. Both were (unit -> unit) plan. The function run stores
the result of the job in a list of Unit. A client passed the first plan to
run, and the list did not contain ().

  $ cat > Collect.lean <<'END'
  > abbrev Tok := ST.Internal.Void IO.RealWorld
  > structure Plan (α : Type) where
  >   job : α
  >   label : String
  > @[noinline] def token : BaseIO Tok := fun w => ⟨w, w⟩
  > def tokens : Plan (BaseIO Tok) := ⟨token, "done"⟩
  > def units : Plan (BaseIO Unit) := ⟨pure (), "done"⟩
  > @[noinline] def run (p : Plan (BaseIO Unit)) : BaseIO (List Unit) := do
  >   let x ← p.job
  >   return [x]
  > def main : IO Unit := do
  >   IO.println ((← run units).contains ())
  > END
  $ ocamlopt_lean -O3 -I _lean -c Collect.lean
  $ ocamlopt_lean -O3 -I _lean Collect.cmx -o collect.exe
  $ ./collect.exe
  true
  $ LEAN_PATH=_lean "${LEAN:-lean}" --run Collect.lean
  true

The client passes the plan of the right type, and a plan that it builds.

  $ cat > collect_values.ml <<'END'
  > module C = Collect
  > let check plan =
  >   let results = C.run plan Lean_value.token in
  >   print_endline (string_of_bool (List.mem () results))
  > END
  $ cat collect_values.ml - > collect_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   check C.units;
  >   check { C.job = (fun _ -> ()); label = "built" }
  > END
  $ ocamlopt_lean -O3 -I _lean Collect.cmx collect_client.ml \
  >   -o collect_client.exe
  $ ./collect_client.exe
  true
  true
  $ ill_typed collect_values.ml <<'END'
  > check C.tokens
  > check { C.job = C.token; label = "built" }
  > END
  check C.tokens: exit 2
  but an expression was expected of type
  check { C.job = C.token; label = "built" }: exit 2
  but an expression was expected of type
  $ grep -e '^val run ' -e '^val units ' -e '^val tokens ' _lean/Collect.mli
  val run : (Lean_value.token -> unit) plan -> Lean_value.token -> unit list
  val units : (Lean_value.token -> unit) plan
  val tokens : (Lean_value.token -> Lean_value.token) plan

The third program has a field whose first parameter is a family of types.
The field holds a partial application of a function that is polymorphic in
the type of that parameter, and that applies it. Lean code passes an erased
value, which can be applied. The parameter was a unit, a client passed (),
and the program ended with a segmentation fault. Lean_value.erased can be
applied as the erased values of Lean code can.

  $ cat > Family.lean <<'END'
  > @[noinline] def through {α : Type} {β : Type 1} (g : β → Nat)
  >     (f : α → β) (a : α) : Nat := g (f a)
  > structure Maker where
  >   make : (Nat → Type) → Nat → Nat
  >   name : String
  > def maker : Maker := ⟨through (fun _ => 5), "maker"⟩
  > def main : IO Unit :=
  >   IO.println (maker.make (fun _ => Nat) 0)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Family.lean
  $ ocamlopt_lean -O3 -I _lean Family.cmx -o family.exe
  $ ./family.exe
  5
  $ LEAN_PATH=_lean "${LEAN:-lean}" --run Family.lean
  5
  $ cat > family_values.ml <<'END'
  > module F = Family
  > let nat = Lean_types.Nat.of_int
  > let show n = print_endline (Lean_types.Nat.to_string n)
  > END
  $ cat family_values.ml - > family_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   show (F.maker.make Lean_value.erased (nat 0))
  > END
  $ ocamlopt_lean -O3 -I _lean Family.cmx family_client.ml \
  >   -o family_client.exe
  $ ./family_client.exe
  5
  $ ill_typed family_values.ml <<'END'
  > show (F.maker.make () (nat 0))
  > END
  show (F.maker.make () (nat 0)): exit 2
  but an expression was expected of type
  $ grep -F -e 'make :' _lean/Family.mli
    make : Lean_value.erased -> Lean_types.Nat.t -> Lean_types.Nat.t;

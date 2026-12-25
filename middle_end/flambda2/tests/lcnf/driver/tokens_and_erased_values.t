In an interface, unit is Lean's Unit and nothing else. The token of the
state of IO, which is the last parameter of an action, and a parameter that
is a type or a family of types were unit as well. They are not the same at
run time. A Unit is (). The token that compiled Lean code passes when it
runs an action through a closure, and every other erased value that it
creates, is a closure that returns itself when applied. The types then let
such a value reach Lean code that takes it for a Unit, and let OxCaml code
pass () where Lean code applies the value. The token now has the type
Lean_value.token, and a type or a family the type Lean_value.erased. OxCaml
code passes the value of the same name for each. The first three programs
below gave a wrong answer or a fault with a client that names no conversion.
The fourth gave a fault with a client whose conversions assert what is true.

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
token and passes a Unit to send. It converts both actions, and prints the
same.

  $ cat > mail_values.ml <<'END'
  > module M = Mail
  > let token = Lean_value.token
  > let action = Lean_value.action0
  > let check make =
  >   let r = M.fresh token in
  >   let n = M.deliver (make r) token in
  >   print_endline (Lean_types.Nat.to_string n);
  >   print_endline (string_of_bool (List.mem () (M.messages r token)))
  > END
  $ cat mail_values.ml - > mail_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   check (fun r -> action (fun _ -> action (M.send r ())))
  > END
  $ ocamlopt_lean -O3 -I _lean Mail.cmx mail_client.ml -o mail_client.exe
  $ ./mail_client.exe
  1
  true

The type checker rejects the two clients that gave the wrong answer, which
pass send r, or the structure that holds it, as the action, here through
the conversion. It also rejects an action that takes its token for a Unit.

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
  > check (fun r -> action (M.send r))
  > check (fun r -> action (M.sender r))
  > check (fun r -> action (fun () -> action (M.send r ())))
  > END
  check (fun r -> action (M.send r)): exit 2
  but an expression was expected of type
  check (fun r -> action (M.sender r)): exit 2
  but an expression was expected of type
  check (fun r -> action (fun () -> action (M.send r ()))): exit 2
  but a pattern was expected which matches values of type
  $ grep -A 3 -x -e 'val deliver :' _lean/Mail.mli
  val deliver :
    (Lean_value.token -> (Lean_value.token -> Lean_types.Nat.t) Lean_value.action0) Lean_value.action0 ->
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
run, and the list did not contain (). A plan of a function is now a
Lean_value.t, as every declared type applied to a function type is. The
function runJob takes the job itself.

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
  > def runJob (job : BaseIO Unit) : BaseIO (List Unit) := run ⟨job, "job"⟩
  > def main : IO Unit := do
  >   IO.println ((← run units).contains ())
  > END
  $ ocamlopt_lean -O3 -I _lean -c Collect.lean
  $ ocamlopt_lean -O3 -I _lean Collect.cmx -o collect.exe
  $ ./collect.exe
  true
  $ LEAN_PATH=_lean "${LEAN:-lean}" --run Collect.lean
  true

The client passes the plan of the right type through
Lean_value.unchecked, and a job that it writes through Lean_value.action0.

  $ cat > collect_values.ml <<'END'
  > module C = Collect
  > let show results = print_endline (string_of_bool (List.mem () results))
  > let check job =
  >   show (C.run_job (Lean_value.action0 job) Lean_value.token)
  > END
  $ cat collect_values.ml - > collect_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   show (C.run (Lean_value.unchecked C.units) Lean_value.token);
  >   check (fun _ -> ())
  > END
  $ ocamlopt_lean -O3 -I _lean Collect.cmx collect_client.ml \
  >   -o collect_client.exe
  $ ./collect_client.exe
  true
  true

The type checker rejects the job that returns the token, a plan without
the conversion, and a plan that the client builds.

  $ ill_typed collect_values.ml <<'END'
  > check C.token
  > show (C.run C.tokens Lean_value.token)
  > show (C.run ({ C.job = C.token; label = "b" } : _ C.plan) Lean_value.token)
  > END
  check C.token: exit 2
  but an expression was expected of type
  show (C.run C.tokens Lean_value.token): exit 2
  but an expression was expected of type
  show (C.run ({ C.job = C.token; label = "b" } : _ C.plan) Lean_value.token): exit 2
  but an expression was expected of type
  $ grep -e '^val run ' -e '^val units ' -e '^val tokens ' \
  >   -e '^val token ' _lean/Collect.mli
  val run : Lean_value.unchecked -> Lean_value.token -> unit list
  val units : Lean_value.t
  val token : Lean_value.token -> Lean_value.token
  val tokens : Lean_value.t
  $ grep -A 3 -x -e 'val run_job :' _lean/Collect.mli
  val run_job :
    (Lean_value.token -> unit) Lean_value.action0 ->
    Lean_value.token ->
    unit list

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

The fourth program has functions that pass a token to a function of the
token that is not an action: the result of an action that returns the token,
the token of the action that calls the function, and the result of an action
that a task ran. Such a token can be (), which is the value
Lean_value.token. The parameter of a function of the token that is not an
action had the type Lean_value.erased, which is the type of a family. A
client supplied a pure function that passed the token that it received to
the field of the third program, which the module has too, and the program
ended with a segmentation fault. The token has the type Lean_value.token in
every position, so the client is rejected, and every value of type
Lean_value.erased is a closure that Lean code can apply.

  $ cat > Relay.lean <<'END'
  > abbrev Tok := ST.Internal.Void IO.RealWorld
  > @[noinline] def through {α : Type} {β : Type 1} (g : β → Nat)
  >     (f : α → β) (a : α) : Nat := g (f a)
  > structure Maker where
  >   make : (Nat → Type) → Nat → Nat
  >   name : String
  > def maker : Maker := ⟨through (fun _ => 5), "maker"⟩
  > @[noinline] def tokOf : BaseIO Tok := fun w => ⟨w, w⟩
  > @[noinline] def relayIO (mk : BaseIO Tok) (f : Tok → Nat) : BaseIO Nat :=
  >   fun w => match mk w with
  >   | ⟨t, w⟩ => ⟨f t, w⟩
  > @[noinline] def app {α β : Type} (f : α → β) (a : α) : β := f a
  > @[noinline] def relayOwn (f : Tok → Nat) : BaseIO Nat :=
  >   fun w => ⟨app f w, w⟩
  > @[noinline] def relayTask (mk : BaseIO Tok) (f : Tok → Nat) :
  >     BaseIO Nat := do
  >   let t ← BaseIO.asTask mk
  >   return f t.get
  > @[noinline] def seven (_ : Tok) : Nat := 7
  > @[noinline] def twice (act : BaseIO Nat) : BaseIO Nat := do
  >   return (← act) + (← act)
  > @[noinline] def each (f : Nat → Tok → Nat) : BaseIO Nat :=
  >   fun w => ⟨f 1 w + f 2 w, w⟩
  > @[noinline] def withType (f : (α : Type) → α → Nat) : Nat := f Nat 3
  > @[noinline] def withFamily (f : (Nat → Type) → Nat) : Nat :=
  >   f (fun _ => Nat)
  > def main : IO Unit := do
  >   IO.println (← relayIO tokOf seven)
  >   IO.println (← relayOwn (fun _ => 8))
  >   IO.println (← relayTask tokOf (fun _ => 9))
  >   IO.println (← twice (fun w => ⟨seven w, w⟩))
  >   IO.println (← each (fun n _ => n))
  >   IO.println (withType (fun _ _ => maker.make (fun _ => Nat) 0))
  >   IO.println (withFamily (fun family => maker.make family 0))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Relay.lean
  $ ocamlopt_lean -O3 -I _lean Relay.cmx -o relay.exe
  $ ./relay.exe
  7
  8
  9
  14
  3
  5
  5
  $ LEAN_PATH=_lean "${LEAN:-lean}" --run Relay.lean
  7
  8
  9
  14
  3
  5
  5

A function of the token that is not an action and an action are one OxCaml
type where Lean code supplies them. The client runs seven, which is such a
function, as the action of twice, through the conversion of an action: the
result of an action is represented by its value. Where Lean code expects a
function of the token that is not an action, the client names the
conversion. The function has a conversion of its own where it follows other
parameters, as in each. An action that the client supplies returns the
token that it received, or Lean_value.token. The erased value that Lean
code passes to a function of the client for a type or a family is a closure
too: the client passes it for the family of the field, and Lean code applies
it.

  $ cat > relay_values.ml <<'END'
  > module R = Relay
  > let nat = Lean_types.Nat.of_int
  > let show n = print_endline (Lean_types.Nat.to_string n)
  > let token = Lean_value.token
  > let pure = Lean_value.unchecked_pure
  > let action = Lean_value.action0
  > let make (family : Lean_value.erased) = R.maker.make family (nat 0)
  > let first n (_ : Lean_value.token) = n
  > END
  $ cat relay_values.ml - > relay_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   show (R.relay_io (action R.tok_of) (pure R.seven) token);
  >   show (R.relay_io (action (fun _ -> token)) (pure (fun _ -> nat 7)) token);
  >   show (R.relay_own (pure (fun _ -> nat 8)) token);
  >   show (R.relay_task (action (fun t -> t)) (pure (fun _ -> nat 9)) token);
  >   show (R.twice (action R.seven) token);
  >   show (R.each (pure (fun n -> pure (fun _ -> n))) token);
  >   show (R.with_type (pure (fun ty _ -> make ty)));
  >   show (R.with_family (pure make))
  > END
  $ ocamlopt_lean -O3 -I _lean Relay.cmx relay_client.ml -o relay_client.exe
  $ ./relay_client.exe
  7
  7
  8
  9
  14
  3
  5
  5

The type checker rejects a function that takes its token for a family, the
token itself for a family, and a function of Lean code without the
conversion: a function of the token that is not an action, an action, and a
function whose function of the token has no conversion of its own.

  $ ill_typed relay_values.ml <<'END'
  > show (R.relay_io (action (fun _ -> token)) (pure make) token)
  > show (R.relay_own (pure make) token)
  > show (make token)
  > show (R.relay_io (action R.tok_of) R.seven token)
  > show (R.relay_io (action R.tok_of) (R.twice (action R.seven)) token)
  > show (R.each (pure first) token)
  > END
  show (R.relay_io (action (fun _ -> token)) (pure make) token): exit 2
  but an expression was expected of type
  show (R.relay_own (pure make) token): exit 2
  but an expression was expected of type
  show (make token): exit 2
  but an expression was expected of type
  show (R.relay_io (action R.tok_of) R.seven token): exit 2
  but an expression was expected of type
  show (R.relay_io (action R.tok_of) (R.twice (action R.seven)) token): exit 2
  but an expression was expected of type
  show (R.each (pure first) token): exit 2
  but an expression was expected of type
  $ grep -A 4 -x -e 'val relay_io :' _lean/Relay.mli
  val relay_io :
    (Lean_value.token -> Lean_value.token) Lean_value.action0 ->
    (Lean_value.token -> Lean_types.Nat.t) Lean_value.unchecked_pure ->
    Lean_value.token ->
    Lean_types.Nat.t
  $ grep -A 1 -x -e 'val each :' _lean/Relay.mli | grep -o \
  >   -e '(Lean_types.Nat.t -> (Lean_value.token -> Lean_types.Nat.t)' \
  >   -e 'Lean_value.unchecked_pure) Lean_value.unchecked_pure ->'
  (Lean_types.Nat.t -> (Lean_value.token -> Lean_types.Nat.t)
  Lean_value.unchecked_pure) Lean_value.unchecked_pure ->
  $ grep -e '^val seven ' -e '^val tok_of ' _lean/Relay.mli
  val seven : Lean_value.token -> Lean_types.Nat.t
  val tok_of : Lean_value.token -> Lean_value.token
  $ grep -A 3 -x -e 'val twice :' _lean/Relay.mli
  val twice :
    (Lean_value.token -> Lean_types.Nat.t) Lean_value.action0 ->
    Lean_value.token ->
    Lean_types.Nat.t

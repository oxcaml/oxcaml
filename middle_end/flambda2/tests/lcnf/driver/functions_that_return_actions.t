For Lean, only the application of an action to the token of the state of
IO is an effect. A function that returns an action, such as Nat → BaseIO
Nat, is a pure function of the parameters before the token: compiled Lean
code shares the application f a, or repeats it, as it does for any pure
function. The interface gave such a function the type of an action, Nat.t
-> unit -> Nat.t, and OxCaml code supplied a function that has an effect
when it receives the number. The interface also gave Unit → BaseIO Nat and
BaseIO (BaseIO Nat) one type as the argument of Plan, and OxCaml code
passed a plan of the second type, which Lean code supplied, where Lean code
expects one of the first. In both cases the Lean function observe read two
different counts between which it runs no action. Only a function whose own
parameter is the token is now an action. A function that returns an action
is a pure function: OxCaml code names Lean_value.unchecked_pure to supply
one, which states that the application to the parameters before the token
has no effect and returns the same action each time. A declared type
applied to the type of such a function is a Lean_value.t, and a type that
has a field of such a type is private.

The program prints, for each of two plans, the count before and after the
jobs are prepared, the results of the two jobs, and the final count.

  $ cat > Jobs.lean <<'END'
  > structure Plan (α : Type) where
  >   job : α
  >   label : String
  > structure Step where
  >   act : Nat → BaseIO Nat
  >   label : String
  > abbrev Counter := IO.Ref Nat
  > abbrev Pair := BaseIO Nat × BaseIO Nat
  > structure Seen where
  >   before : Nat
  >   after : Nat
  >   jobs : Pair
  > def fresh : BaseIO Counter := IO.mkRef 0
  > def inspect (r : Counter) : BaseIO Nat := r.get
  > def tick (r : Counter) : BaseIO Nat := r.modifyGet fun n => (n, n + 1)
  > def curried (r : Counter) : Plan (Unit → BaseIO Nat) :=
  >   ⟨fun () => tick r, "jobs"⟩
  > def nested (r : Counter) : Plan (BaseIO (BaseIO Nat)) :=
  >   ⟨do
  >     let n ← tick r
  >     return pure n, "jobs"⟩
  > @[noinline] def prepare (p : Plan (Unit → BaseIO Nat)) : Pair :=
  >   (p.job (), p.job ())
  > @[noinline] def run (jobs : Pair) : BaseIO (Nat × Nat) := do
  >   let a ← jobs.1
  >   let b ← jobs.2
  >   return (a, b)
  > @[noinline] def observe (r : Counter) (p : Plan (Unit → BaseIO Nat)) :
  >     BaseIO Seen := do
  >   let a ← inspect r
  >   let jobs := prepare p
  >   let b ← inspect r
  >   return ⟨a, b, jobs⟩
  > @[noinline] def observeWith (r : Counter) (f : Nat → BaseIO Nat) :
  >     BaseIO Seen := fun w =>
  >   let ⟨a, w⟩ := inspect r w
  >   let j := f 7
  >   let ⟨b, w⟩ := inspect r w
  >   ⟨⟨a, b, (j, j)⟩, w⟩
  > def observeStep (r : Counter) (s : Step) : BaseIO Seen :=
  >   observeWith r s.act
  > def step (r : Counter) : Step := ⟨fun _ => tick r, "step"⟩
  > def flatten (act : BaseIO (BaseIO Nat)) : BaseIO Nat := do (← act)
  > def tickOf (r : Counter) : Unit → BaseIO Nat := fun () => tick r
  > def report (r : Counter) (s : Seen) : IO Unit := do
  >   let (c, d) ← run s.jobs
  >   IO.println s!"{s.before} {s.after} {c} {d} {← inspect r}"
  > def main : IO Unit := do
  >   let r ← fresh
  >   report r (← observe r (curried r))
  >   let r ← fresh
  >   report r (← observeWith r fun _ => tick r)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Jobs.lean
  $ ocamlopt_lean -O3 -I _lean Jobs.cmx -o jobs.exe
  $ ./jobs.exe
  0 0 0 1 2
  0 0 0 1 2

Lean itself prints the same.

  $ LEAN_PATH=_lean "${LEAN:-lean}" --run Jobs.lean
  0 0 0 1 2
  0 0 0 1 2

A client that states that its functions are pure up to the token prints
the same. It converts the plan that Lean code supplied, which is a
Lean_value.t, and the function that it writes. It calls the function tick,
which Lean code supplied, without a conversion. A function written as
fun _ _ -> ... has no effect before it receives the token. The last line
passes an action that returns the action tickOf r () where Lean code
expects an action that returns an action. The function tickOf r is not
such an action: it takes a Unit, and the token that Lean code passes when
it runs an action is not one (see tokens_and_erased_values.t). The two Lean
types were one OxCaml type where Lean code supplies them. They are now
unit -> Lean_value.token -> Nat.t and Lean_value.token -> Lean_value.token
-> Nat.t.

  $ cat > jobs_values.ml <<'END'
  > module J = Jobs
  > let nat = Lean_types.Nat.to_string
  > let token = Lean_value.token
  > let report r (s : J.seen) =
  >   let c, d = J.run s.jobs token in
  >   let counts = [ s.before; s.after; c; d; J.inspect r token ] in
  >   print_endline (String.concat " " (List.map nat counts))
  > let eager r _ =
  >   let n = J.tick r token in
  >   fun (_ : Lean_value.token) -> n
  > END
  $ cat jobs_values.ml - > jobs_client.ml <<'END'
  > let pure = Lean_value.unchecked_pure
  > let () =
  >   Lean_program.start ();
  >   let r = J.fresh token in
  >   report r (J.observe r (Lean_value.unchecked (J.curried r)) token);
  >   let r = J.fresh token in
  >   report r (J.observe_with r (pure (fun _ _ -> J.tick r token)) token);
  >   let r = J.fresh token in
  >   report r (J.observe_with r (pure (fun _ -> J.tick r)) token);
  >   let r = J.fresh token in
  >   report r (J.observe_step r (J.step r) token);
  >   let r = J.fresh token in
  >   print_endline (nat (J.flatten (fun _ -> J.tick_of r ()) token))
  > END
  $ ocamlopt_lean -O3 -I _lean Jobs.cmx jobs_client.ml -o jobs_client.exe
  $ ./jobs_client.exe
  0 0 0 1 2
  0 0 0 1 2
  0 0 0 1 2
  0 0 0 1 2
  0

The type checker rejects the clients that made observe read two different
counts: the plan of the other type, and a function that ticks the counter
when it receives the number. It also rejects that function in a field, the
plan of the right type without the conversion, a plan that the client
builds, and a function that has no effect before the token without the
conversion. The last client passes tickOf r as an action that returns an
action.

  $ while IFS= read -r use; do
  >   { cat jobs_values.ml; echo "let _ = fun r -> $use"; } \
  >     > jobs_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c jobs_ill_typed.ml > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' \
  >     -e 'This expression should not be a function' \
  >     -e 'Cannot create values of the private type' ill_typed.log
  > done <<'END'
  > J.observe r (J.nested r) token
  > J.observe_with r (eager r) token
  > J.observe_step r { J.act = eager r; label = "step" } token
  > J.observe r (J.curried r) token
  > J.observe r { J.job = (fun () -> eager r ()); label = "jobs" } token
  > J.observe_with r (fun _ -> J.tick r) token
  > J.flatten (J.tick_of r) token
  > END
  J.observe r (J.nested r) token: exit 2
  but an expression was expected of type
  J.observe_with r (eager r) token: exit 2
  but an expression was expected of type
  J.observe_step r { J.act = eager r; label = "step" } token: exit 2
  Cannot create values of the private type
  J.observe r (J.curried r) token: exit 2
  but an expression was expected of type
  J.observe r { J.job = (fun () -> eager r ()); label = "jobs" } token: exit 2
  but an expression was expected of type
  J.observe_with r (fun _ -> J.tick r) token: exit 2
  This expression should not be a function
  J.flatten (J.tick_of r) token: exit 2
  but an expression was expected of type
  $ grep -v -e '^$' -e '^(\*' _lean/Jobs.mli
  type 'a plan = {
    job : 'a;
    label : string;
  }
  and seen = {
    before : Lean_types.Nat.t;
    after : Lean_types.Nat.t;
    jobs : (Lean_value.token -> Lean_types.Nat.t) * (Lean_value.token -> Lean_types.Nat.t);
  }
  and step = private {
    act : Lean_types.Nat.t -> Lean_value.token -> Lean_types.Nat.t;
    label : string;
  }
  val curried :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    Lean_value.t
  val tick :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    Lean_value.token ->
    Lean_types.Nat.t
  val flatten :
    (Lean_value.token -> Lean_value.token -> Lean_types.Nat.t) ->
    Lean_value.token ->
    Lean_types.Nat.t
  val fresh :
    Lean_value.token ->
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref
  val inspect :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    Lean_value.token ->
    Lean_types.Nat.t
  val main : Lean_value.token -> (unit, Init__System__IOError.io_error) result
  val report :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    seen ->
    Lean_value.token ->
    (unit, Init__System__IOError.io_error) result
  val run :
    (Lean_value.token -> Lean_types.Nat.t) * (Lean_value.token -> Lean_types.Nat.t) ->
    Lean_value.token ->
    Lean_types.Nat.t * Lean_types.Nat.t
  val observe_with :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    (Lean_types.Nat.t -> Lean_value.token -> Lean_types.Nat.t) Lean_value.unchecked_pure ->
    Lean_value.token ->
    seen
  val observe :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    Lean_value.unchecked ->
    Lean_value.token ->
    seen
  val prepare :
    Lean_value.unchecked ->
    (Lean_value.token -> Lean_types.Nat.t) * (Lean_value.token -> Lean_types.Nat.t)
  val nested :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    (Lean_value.token -> Lean_value.token -> Lean_types.Nat.t) plan
  val observe_step :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    step ->
    Lean_value.token ->
    seen
  val step :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    step
  val tick_of :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    unit ->
    Lean_value.token ->
    Lean_types.Nat.t

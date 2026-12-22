For Lean, only the application of an action to the token of the state of
IO is an effect. A function that returns an action, such as Nat → BaseIO
Nat, is a pure function of the parameters before the token: compiled Lean
code shares the application f a, or repeats it, as it does for any pure
function. An OxCaml function of that type can have an effect when it
receives the number. With such a function, the Lean function observe read
two different counts between which it runs no action. Unit → BaseIO Nat
and BaseIO (BaseIO Nat) were also one OxCaml type as the argument of Plan,
and observe did the same with a plan of the second type, which Lean code
supplied, where it expects one of the first.

Where OxCaml code supplies an action, or a function that returns one, the
interface has the type Lean_value.actionN, where N is the number of the
parameters before the token. The conversion of that name returns a
function that takes these parameters and the token together, so no code of
the client runs before the token arrives. The value of an action is
converted on its own, so the two types above differ. A declared type
applied to a function type is a Lean_value.t, and a type that has a field
whose type contains a function type is private.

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

A client that converts its functions prints the same. It converts the plan
that Lean code supplied, which is a Lean_value.t. The second function has
no effect before it receives the token. The third, eager, ticks the counter
when it receives the number: the function that Lean_value.action1 returns
calls it when the token arrives, so the counts are those of Lean. The
fourth returns an action that Lean code supplied. report passes the two
jobs of a result back to Lean code, each through Lean_value.action0. The
last line passes an action whose value is the action tickOf r (), with a
conversion for each. The function tickOf r is not such an action: it
takes a Unit, and the token that Lean code passes when it runs an action
is not one (see tokens_and_erased_values.t).

  $ cat > jobs_values.ml <<'END'
  > module J = Jobs
  > let nat = Lean_types.Nat.to_string
  > let token = Lean_value.token
  > let action0 = Lean_value.action0
  > let action1 = Lean_value.action1
  > let report r (s : J.seen) =
  >   let first, second = s.jobs in
  >   let c, d = J.run (action0 first, action0 second) token in
  >   let counts = [ s.before; s.after; c; d; J.inspect r token ] in
  >   print_endline (String.concat " " (List.map nat counts))
  > let eager r _ =
  >   let n = J.tick r token in
  >   fun (_ : Lean_value.token) -> n
  > END
  $ cat jobs_values.ml - > jobs_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   let r = J.fresh token in
  >   report r (J.observe r (Lean_value.unchecked (J.curried r)) token);
  >   let r = J.fresh token in
  >   report r (J.observe_with r (action1 (fun _ _ -> J.tick r token)) token);
  >   let r = J.fresh token in
  >   report r (J.observe_with r (action1 (eager r)) token);
  >   let r = J.fresh token in
  >   report r (J.observe_with r (action1 (fun _ -> J.tick r)) token);
  >   let r = J.fresh token in
  >   report r (J.observe_step r (J.step r) token);
  >   let r = J.fresh token in
  >   let inner = action0 (J.tick_of r ()) in
  >   print_endline (nat (J.flatten (action0 (fun _ -> inner)) token))
  > END
  $ ocamlopt_lean -O3 -I _lean Jobs.cmx jobs_client.ml -o jobs_client.exe
  $ ./jobs_client.exe
  0 0 0 1 2
  0 0 0 1 2
  0 0 0 1 2
  0 0 0 1 2
  0 0 0 1 2
  0

The type checker rejects a client that passes a function without its
conversion: the function eager, an action that returns an action, a pair
of actions that Lean code supplied, and the value of an action. It rejects
the conversion of a pure function and the conversion for another number
of parameters. It also rejects the plan of the other type, the plan of the
right type without its conversion, a plan that the client builds, and a
function in a field of a type that only Lean code builds.

  $ while IFS= read -r use; do
  >   { cat jobs_values.ml; echo "let _ = fun r -> $use"; } \
  >     > jobs_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c jobs_ill_typed.ml > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' \
  >     -e 'This expression should not be a function' \
  >     -e 'Cannot create values of the private type' ill_typed.log
  > done <<'END'
  > J.observe_with r (eager r) token
  > J.observe_with r (fun _ -> J.tick r) token
  > J.flatten (J.tick_of r) token
  > J.run (J.tick r, J.tick r) token
  > J.flatten (action0 (fun _ -> J.tick_of r ())) token
  > J.observe_with r (Lean_value.unchecked_pure (eager r)) token
  > J.observe_with r (action0 (eager r)) token
  > J.observe r (J.nested r) token
  > J.observe r (J.curried r) token
  > J.observe r { J.job = (fun () -> eager r ()); label = "jobs" } token
  > J.observe_step r { J.act = eager r; label = "step" } token
  > END
  J.observe_with r (eager r) token: exit 2
  but an expression was expected of type
  J.observe_with r (fun _ -> J.tick r) token: exit 2
  This expression should not be a function
  J.flatten (J.tick_of r) token: exit 2
  but an expression was expected of type
  J.run (J.tick r, J.tick r) token: exit 2
  but an expression was expected of type
  J.flatten (action0 (fun _ -> J.tick_of r ())) token: exit 2
  but an expression was expected of type
  J.observe_with r (Lean_value.unchecked_pure (eager r)) token: exit 2
  but an expression was expected of type
  J.observe_with r (action0 (eager r)) token: exit 2
  but an expression was expected of type
  J.observe r (J.nested r) token: exit 2
  but an expression was expected of type
  J.observe r (J.curried r) token: exit 2
  but an expression was expected of type
  J.observe r { J.job = (fun () -> eager r ()); label = "jobs" } token: exit 2
  but an expression was expected of type
  J.observe_step r { J.act = eager r; label = "step" } token: exit 2
  Cannot create values of the private type
  $ grep -v -e '^$' -e '^(\*' _lean/Jobs.mli
  type 'a plan = {
    job : 'a;
    label : string;
  }
  and seen = private {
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
    (Lean_value.token -> (Lean_value.token -> Lean_types.Nat.t) Lean_value.action0) Lean_value.action0 ->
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
    (Lean_value.token -> Lean_types.Nat.t) Lean_value.action0 * (Lean_value.token -> Lean_types.Nat.t) Lean_value.action0 ->
    Lean_value.token ->
    Lean_types.Nat.t * Lean_types.Nat.t
  val observe_with :
    (Lean_types.Real_world.t, Lean_types.Nat.t) Init__System__ST.st_ref ->
    (Lean_types.Nat.t -> Lean_value.token -> Lean_types.Nat.t) Lean_value.action1 ->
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
    Lean_value.t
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

A parameter of the type of the token that comes before the action is a
parameter like the others, wherever it is. The conversion keeps it, with
the other parameters, until the token of the action arrives. The parameter
of each function below is a Lean_value.action2, and the functions of the
client run only when the jobs do. The interface used to give the parameter
of prepare the conversion of a pure function, with a conversion of an
action inside it for the part that starts at the first token.

  $ cat > Tokenfirst.lean <<'END'
  > abbrev Tok := ST.Internal.Void IO.RealWorld
  > @[noinline] def prepare (f : Nat → Tok → BaseIO Nat) :
  >     Nat × (Tok → BaseIO Nat) := (7, f 7)
  > def prepareFirst (f : Tok → Nat → BaseIO Nat) : Tok → BaseIO Nat :=
  >   fun t => f t 8
  > END
  $ cat > tokenfirst_client.ml <<'END'
  > module T = Tokenfirst
  > let token = Lean_value.token
  > let show n = print_endline (Lean_types.Nat.to_string n)
  > let () =
  >   let calls = ref 0 in
  >   let eager n =
  >     incr calls;
  >     fun (_ : Lean_value.token) (_ : Lean_value.token) -> n
  >   in
  >   let late (_ : Lean_value.token) n (_ : Lean_value.token) =
  >     incr calls;
  >     n
  >   in
  >   let _, job = T.prepare (Lean_value.action2 eager) in
  >   let first = T.prepare_first (Lean_value.action2 late) in
  >   Printf.printf "calls before the jobs run: %d\n" !calls;
  >   show (job token token);
  >   show (first token token);
  >   Printf.printf "calls: %d\n" !calls
  > END
  $ ocamlopt_lean -O3 -I _lean -c Tokenfirst.lean
  $ ocamlopt_lean -O3 -I _lean Tokenfirst.cmx tokenfirst_client.ml \
  >   -o tokenfirst.exe
  $ ./tokenfirst.exe
  calls before the jobs run: 0
  7
  8
  calls: 2
  $ grep -A 1 -e '^val prepare' _lean/Tokenfirst.mli
  val prepare :
    (Lean_types.Nat.t -> Lean_value.token -> Lean_value.token -> Lean_types.Nat.t) Lean_value.action2 ->
  --
  val prepare_first :
    (Lean_value.token -> Lean_types.Nat.t -> Lean_value.token -> Lean_types.Nat.t) Lean_value.action2 ->

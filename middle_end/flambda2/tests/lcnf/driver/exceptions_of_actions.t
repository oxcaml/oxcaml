Compiled Lean code has no exception handlers. An exception of an action
that OxCaml code passed to Lean code used to abandon the Lean code that ran
the action: guarded below sets a flag and resets it in a finally, and the
client caught the exception and found the flag still set. Where OxCaml
code supplies an action, the interface now has the type Lean_value.actionN,
where N is the number of the parameters before the token, and the client
names the conversion of that name. The function that the conversion
returns ends the program when the action raises: it prints one line on
standard error, and the status is 2. This holds in every position in which
OxCaml code supplies an action: a parameter, an element of a list, an
option or an array, the result of a function of the client, the value of
another action, and an argument of a Lean function that builds a type
which only Lean code builds. An action that Lean code supplied needs the
conversion too, to be passed back. A function with more than fifteen
parameters before the token has no conversion: it is a
Lean_value.unchecked.

  $ cat > Guard.lean <<'END'
  > def newFlag : BaseIO (IO.Ref Bool) := IO.mkRef false
  > def isSet (flag : IO.Ref Bool) : BaseIO Bool := flag.get
  > def guarded (flag : IO.Ref Bool) (act : IO Unit) : IO Unit := do
  >   flag.set true
  >   try act finally flag.set false
  > def inTask (act : IO Unit) (dedicated : Bool) : BaseIO Unit := do
  >   let priority :=
  >     if dedicated then Task.Priority.dedicated else Task.Priority.default
  >   let task ← IO.asTask act priority
  >   let _ ← IO.wait task
  > def each (acts : List (Nat → IO Unit)) : IO Unit := acts.forM (· 7)
  > def first (act? : Option (IO Unit)) : IO Unit := act?.getD (pure ())
  > def all (acts : Array (IO Unit)) : IO Unit := acts.forM id
  > def made (make : Unit → List (IO Unit)) : IO Unit := (make ()).forM id
  > def twice (act : BaseIO (IO Unit)) : IO Unit := do
  >   let inner ← act
  >   inner
  >   inner
  > structure Hooks where
  >   before : IO Unit
  >   after : IO Unit
  > def hooks (before after : IO Unit) : Hooks := ⟨before, after⟩
  > def runHooks (h : Hooks) : IO Unit := do h.before; h.after
  > def again : IO Unit := IO.println "a Lean action"
  > def wide (f : Nat → Nat → Nat → Nat → Nat → Nat → Nat → Nat → Nat → Nat →
  >     Nat → Nat → Nat → Nat → Nat → Nat → IO Unit) : IO Unit :=
  >   f 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15
  > END
  $ cat > guard_values.ml <<'END'
  > module G = Guard
  > let token = Lean_value.token
  > let action = Lean_value.action0
  > let boom (_ : Lean_value.token) = failwith "boom"
  > let say text (_ : Lean_value.token) = Ok (print_endline text)
  > END

The client takes the place of the action that raises as its argument. With
"none", no action raises, and the client passes an action in each position.
The task of "unstarted pool" is created before Lean_program.start, and runs
in the domain that creates it.

  $ cat guard_values.ml - > guard_client.ml <<'END'
  > let ok = function Ok () -> () | Error _ -> print_endline "an IO error"
  > let () =
  >   let place = Sys.argv.(1) in
  >   if place <> "unstarted pool" then Lean_program.start ();
  >   let flag = G.new_flag token in
  >   let act = action (if place = "none" then say "guarded" else boom) in
  >   (try
  >      match place with
  >      | "none" | "main" -> ok (G.guarded flag act token)
  >      | "task" | "unstarted pool" -> G.in_task act false token
  >      | "dedicated task" -> G.in_task act true token
  >      | "list" -> ok (G.each [ Lean_value.action1 (fun _ -> boom) ] token)
  >      | "value" -> ok (G.twice (action (fun _ -> action boom)) token)
  >      | _ -> invalid_arg place
  >    with Failure _ -> print_endline "the client caught the exception");
  >   Printf.printf "the flag is set after the call: %b\n"
  >     (G.is_set flag token);
  >   ok (G.each [ Lean_value.action1 (fun _ -> say "list") ] token);
  >   ok (G.first (Some (action (say "option"))) token);
  >   ok (G.all (Lean_types.Array.of_list [ action (say "array") ]) token);
  >   let make () = [ action (say "result") ] in
  >   ok (G.made (Lean_value.unchecked_pure make) token);
  >   ok (G.twice (action (fun _ -> action (say "value"))) token);
  >   let hooks = G.hooks (action (say "before")) (action (say "after")) in
  >   ok (G.run_hooks hooks token);
  >   ok (G.guarded flag (action G.again) token)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Guard.lean
  $ ocamlopt_lean -O3 -I _lean Guard.cmx guard_client.ml -o guard.exe
  $ ./guard.exe none
  guarded
  the flag is set after the call: false
  list
  option
  array
  result
  value
  value
  before
  after
  a Lean action

An action that raises ends the program where it raises, on the main
domain, in a task of the pool, in a dedicated task, and in a task that is
created before the pool starts. The handler of the client does not run.

  $ for place in main task "dedicated task" "unstarted pool" list value; do
  >   ./guard.exe "$place" 2>&1
  >   echo "$place: status $?"
  > done
  Lean runtime: an OxCaml function called by Lean code raised Failure("boom")
  main: status 2
  Lean runtime: an OxCaml function called by Lean code raised Failure("boom")
  task: status 2
  Lean runtime: an OxCaml function called by Lean code raised Failure("boom")
  dedicated task: status 2
  Lean runtime: an OxCaml function called by Lean code raised Failure("boom")
  unstarted pool: status 2
  Lean runtime: an OxCaml function called by Lean code raised Failure("boom")
  list: status 2
  Lean runtime: an OxCaml function called by Lean code raised Failure("boom")
  value: status 2

The end of the program runs no at_exit function and no exception printer of
the client. The Lean code that ran the action is abandoned part of the way
through: here the flag is still set, and in another program a reference
could be taken or a lock locked. A function that the client registered with
at_exit, or an exception printer that it registered, could wait indefinitely
for such a value. The client below registers both, and each reads the flag
through Lean code. When no action raises, the function registered with
at_exit runs at the end of the program. When the action raises, neither
runs, in any of the four places. The default printer prints the exception,
after the output that the client had buffered.

  $ cat guard_values.ml - > guard_host.ml <<'END'
  > exception Refused
  > let () =
  >   let place = Sys.argv.(1) in
  >   if place <> "unstarted pool" then Lean_program.start ();
  >   let flag = G.new_flag token in
  >   let state who =
  >     Printf.sprintf "%s: the flag is set: %b" who (G.is_set flag token)
  >   in
  >   at_exit (fun () -> print_endline (state "at_exit"));
  >   (Printexc.register_printer [@alert "-unsafe_multidomain"]) (function
  >     | Refused -> Some (state "printer")
  >     | _ -> None);
  >   print_string "buffered output\n";
  >   let refuse (_ : Lean_value.token) =
  >     if place = "none" then Ok () else raise Refused
  >   in
  >   let guarded = G.guarded flag (action refuse) in
  >   match place with
  >   | "none" | "main" -> ignore (guarded token : (unit, _) result)
  >   | "task" | "unstarted pool" -> G.in_task (action guarded) false token
  >   | "dedicated task" -> G.in_task (action guarded) true token
  >   | _ -> invalid_arg place
  > END
  $ ocamlopt_lean -O3 -I _lean Guard.cmx guard_host.ml -o guard_host.exe
  $ for place in none main task "dedicated task" "unstarted pool"; do
  >   ./guard_host.exe "$place" 2>&1
  >   echo "$place: status $?"
  > done
  buffered output
  at_exit: the flag is set: false
  none: status 0
  buffered output
  Lean runtime: an OxCaml function called by Lean code raised Guard_host.Refused
  main: status 2
  buffered output
  Lean runtime: an OxCaml function called by Lean code raised Guard_host.Refused
  task: status 2
  buffered output
  Lean runtime: an OxCaml function called by Lean code raised Guard_host.Refused
  dedicated task: status 2
  buffered output
  Lean runtime: an OxCaml function called by Lean code raised Guard_host.Refused
  unstarted pool: status 2

Asynchronous code of the client can still run at this end. Here the client
handles SIGPIPE, and its standard output is a pipe that nothing reads: the
flush of the buffered output raises the signal, and the handler runs before
the line is printed. An action that raises Out_of_memory ends the program
with the message of Lean's internal panic and status 1.

  $ cat guard_values.ml - > guard_signal.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   let place = Sys.argv.(1) in
  >   let flag = G.new_flag token in
  >   if place = "closed pipe" then begin
  >     (Sys.set_signal [@alert "-unsafe_multidomain"]) Sys.sigpipe
  >       (Signal_handle (fun _ -> prerr_endline "the handler of SIGPIPE"));
  >     let read, write = Unix.pipe () in
  >     Unix.close read;
  >     Unix.dup2 write Unix.stdout;
  >     Unix.close write;
  >     print_string "buffered output\n"
  >   end;
  >   let refuse (_ : Lean_value.token) =
  >     if place = "out of memory" then raise Out_of_memory else raise Exit
  >   in
  >   ignore (G.guarded flag (action refuse) token : (unit, _) result)
  > END
  $ ocamlopt_lean -O3 -I _lean Guard.cmx guard_signal.ml -o guard_signal.exe
  $ for place in "closed pipe" "out of memory"; do
  >   ./guard_signal.exe "$place" 2>&1
  >   echo "$place: status $?"
  > done
  the handler of SIGPIPE
  Lean runtime: an OxCaml function called by Lean code raised Stdlib.Exit
  closed pipe: status 2
  INTERNAL PANIC: out of memory
  out of memory: status 1

The type checker rejects an action without its conversion in each
position: a function of the client, a function that Lean code supplied, an
element of a list, of an option and of an array, the result of a function
of the client, and the value of an action. It rejects the conversion for
another number of parameters and the conversion of a pure function. It
also rejects a client that builds the structure of two actions, and a
function for the parameter of wide.

  $ while IFS= read -r use; do
  >   { cat guard_values.ml; echo "let _ = fun flag -> $use"; } \
  >     > guard_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c guard_ill_typed.ml > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' \
  >     -e 'This expression should not be a function' \
  >     -e 'Cannot create values of the private type' ill_typed.log
  > done <<'END'
  > G.guarded flag boom token
  > G.guarded flag (fun _ -> Ok ()) token
  > G.guarded flag G.again token
  > G.each [ (fun _ -> boom) ] token
  > G.first (Some boom) token
  > G.all (Lean_types.Array.of_list [ boom ]) token
  > G.made (Lean_value.unchecked_pure (fun () -> [ boom ])) token
  > G.twice (action (fun _ -> boom)) token
  > G.guarded flag (Lean_value.action1 (fun _ -> boom)) token
  > G.each [ action boom ] token
  > G.guarded flag (Lean_value.unchecked_pure boom) token
  > G.run_hooks { G.before = boom; after = boom } token
  > G.wide (fun _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ -> boom) token
  > END
  G.guarded flag boom token: exit 2
  but an expression was expected of type
  G.guarded flag (fun _ -> Ok ()) token: exit 2
  This expression should not be a function
  G.guarded flag G.again token: exit 2
  but an expression was expected of type
  G.each [ (fun _ -> boom) ] token: exit 2
  This expression should not be a function
  G.first (Some boom) token: exit 2
  but an expression was expected of type
  G.all (Lean_types.Array.of_list [ boom ]) token: exit 2
  but an expression was expected of type
  G.made (Lean_value.unchecked_pure (fun () -> [ boom ])) token: exit 2
  but an expression was expected of type
  G.twice (action (fun _ -> boom)) token: exit 2
  but an expression was expected of type
  G.guarded flag (Lean_value.action1 (fun _ -> boom)) token: exit 2
  but an expression was expected of type
  G.each [ action boom ] token: exit 2
  but an expression was expected of type
  G.guarded flag (Lean_value.unchecked_pure boom) token: exit 2
  but an expression was expected of type
  G.run_hooks { G.before = boom; after = boom } token: exit 2
  Cannot create values of the private type
  G.wide (fun _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ -> boom) token: exit 2
  This expression should not be a function
  $ grep -v -e '^$' -e '^(\*' _lean/Guard.mli
  type hooks = private {
    before : Lean_value.token -> (unit, Init__System__IOError.io_error) result;
    after : Lean_value.token -> (unit, Init__System__IOError.io_error) result;
  }
  val again : Lean_value.token -> (unit, Init__System__IOError.io_error) result
  val all :
    (Lean_value.token -> (unit, Init__System__IOError.io_error) result) Lean_value.action0 Lean_types.Array.t ->
    Lean_value.token ->
    (unit, Init__System__IOError.io_error) result
  val each :
    (Lean_types.Nat.t -> Lean_value.token -> (unit, Init__System__IOError.io_error) result) Lean_value.action1 list ->
    Lean_value.token ->
    (unit, Init__System__IOError.io_error) result
  val first :
    (Lean_value.token -> (unit, Init__System__IOError.io_error) result) Lean_value.action0 option ->
    Lean_value.token ->
    (unit, Init__System__IOError.io_error) result
  val guarded :
    (Lean_types.Real_world.t, bool) Init__System__ST.st_ref ->
    (Lean_value.token -> (unit, Init__System__IOError.io_error) result) Lean_value.action0 ->
    Lean_value.token ->
    (unit, Init__System__IOError.io_error) result
  val hooks :
    (Lean_value.token -> (unit, Init__System__IOError.io_error) result) Lean_value.action0 ->
    (Lean_value.token -> (unit, Init__System__IOError.io_error) result) Lean_value.action0 ->
    hooks
  val in_task :
    (Lean_value.token -> (unit, Init__System__IOError.io_error) result) Lean_value.action0 ->
    bool ->
    Lean_value.token ->
    unit
  val is_set :
    (Lean_types.Real_world.t, bool) Init__System__ST.st_ref ->
    Lean_value.token ->
    bool
  val made :
    (unit -> (Lean_value.token -> (unit, Init__System__IOError.io_error) result) Lean_value.action0 list) Lean_value.unchecked_pure ->
    Lean_value.token ->
    (unit, Init__System__IOError.io_error) result
  val new_flag :
    Lean_value.token ->
    (Lean_types.Real_world.t, bool) Init__System__ST.st_ref
  val run_hooks :
    hooks ->
    Lean_value.token ->
    (unit, Init__System__IOError.io_error) result
  val twice :
    (Lean_value.token -> (Lean_value.token -> (unit, Init__System__IOError.io_error) result) Lean_value.action0) Lean_value.action0 ->
    Lean_value.token ->
    (unit, Init__System__IOError.io_error) result
  val wide :
    Lean_value.unchecked ->
    Lean_value.token ->
    (unit, Init__System__IOError.io_error) result

A thread that the code of a task creates is not a worker of the pool. While
it sleeps, or waits for a promise, the task that created it still counts
as running, so the end of the program waits for that task: an action that
OxCaml code passes to BaseIO.asTask finishes after the main thread has
returned. A wait in such a thread used to mark the worker, or the domain of
a dedicated task, as waiting, and the program ended without the rest of the
action. The action continues only when the main thread has printed its line,
so the order of the two lines does not depend on timing.

The threads library is not in the standard library of the build, where
-I +threads would look for it. The command that links the program names the
directories of the build that have the interfaces, the compiled units and
the archive of the library.

  $ threads=../../../../../otherlibs/systhreads

  $ cat > Threadtask.lean <<'END'
  > def launch (dedicated : Bool) (action : BaseIO Unit) : BaseIO Unit := do
  >   discard <|
  >     BaseIO.asTask action
  >       (prio := if dedicated then .dedicated else .default)
  > def newGate : BaseIO (IO.Promise Unit) := IO.Promise.new
  > def signalGate (gate : IO.Promise Unit) : BaseIO Unit := gate.resolve ()
  > def waitGate (gate : IO.Promise Unit) : BaseIO Unit := do
  >   discard <| IO.wait gate.result?
  > END
  $ cat > threadtask_client.ml <<'END'
  > module T = Threadtask
  > let token = Lean_value.token
  > let () =
  >   Lean_program.start ();
  >   let gate = T.new_gate token in
  >   let ready = Atomic.make false in
  >   let returned = Atomic.make false in
  >   let child () =
  >     Atomic.set ready true;
  >     if String.equal Sys.argv.(2) "wait"
  >     then T.wait_gate gate token
  >     else Thread.delay 0.1
  >   in
  >   let action (_ : Lean_value.token) =
  >     let thread = Thread.create child () in
  >     while not (Atomic.get returned) do
  >       Thread.delay 0.001
  >     done;
  >     T.signal_gate gate token;
  >     Thread.join thread;
  >     print_endline "the action has finished"
  >   in
  >   let action = Lean_value.action0 action in
  >   T.launch (String.equal Sys.argv.(1) "dedicated") action token;
  >   while not (Atomic.get ready) do
  >     Thread.delay 0.001
  >   done;
  >   Thread.delay 0.1;
  >   print_endline "the main thread returns";
  >   Atomic.set returned true
  > END
  $ ocamlopt_lean -O3 -I _lean -c Threadtask.lean
  $ ocamlopt_lean -O3 -I _lean -I $threads/byte/.threads.objs/byte \
  >   -I $threads/native/.threadsnat.objs/native -I $threads/native \
  >   unix.cmxa threadsnat.cmxa Threadtask.cmx threadtask_client.ml \
  >   -o threadtask.exe
  $ for task in pool dedicated; do
  >   for kind in delay wait; do
  >     ./threadtask.exe "$task" "$kind" || echo "status $?"
  >   done
  > done
  the main thread returns
  the action has finished
  the main thread returns
  the action has finished
  the main thread returns
  the action has finished
  the main thread returns
  the action has finished

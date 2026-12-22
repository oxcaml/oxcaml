Two threads of one domain run Lean code at once. Each has its own task and
its own redirected streams, and holds what it has itself taken. A reference
that one thread is modifying stays taken while the other thread enters and
leaves a task, and a thread inside a task waits for a reference that the
other thread has taken. The runtime used to keep the state of the running
code for each domain, so the threads of a domain shared one task, one set
of redirected streams and one count of what is held.

The threads library is not in the standard library of the build, where
-I +threads would look for it. The command that links the program names the
directories of the build that have the interfaces, the compiled units and
the archive of the library.

  $ threads=../../../../../otherlibs/systhreads

  $ cat > Threadrefs.lean <<'END'
  > def newRef (x : Nat) : IO (IO.Ref Nat) := IO.mkRef x
  > def read (r : IO.Ref Nat) : IO Nat := r.get
  > def update (r : IO.Ref Nat) (f : Nat → Nat) : IO Unit := r.modify f
  > /-- Applies the function in a task that runs where it is created. -/
  > def inTaskHere (f : Nat → Nat) (n : Nat) : IO Nat := do
  >   let task := (Task.pure n).map (sync := true) f
  >   return task.get
  > /-- Applies the function in a task of the pool. -/
  > def inTask (f : Nat → Nat) (n : Nat) : IO Nat := do
  >   let task := Task.spawn fun _ => f n
  >   return task.get
  > def say (line : String) : IO Unit := IO.println line
  > /-- What is printed while standard output is redirected. -/
  > def captured (f : Nat → Nat) : IO String := do
  >   let (text, _) ← IO.FS.withIsolatedStreams (IO.println (f 0))
  >   return text
  > END
  $ cat > threadrefs_client.ml <<'END'
  > module R = Threadrefs
  > let nat = Lean_types.Nat.of_int
  > let int = Lean_types.Nat.to_int
  > let ok = function Ok x -> x | Error _ -> failwith "an IO error"
  > let token = Lean_value.token
  > let read r = int (ok (R.read r token))
  > let pure = Lean_value.unchecked_pure
  > let wait_for flag =
  >   while not (Atomic.get flag) do
  >     Thread.yield ()
  >   done
  > let attempt what f =
  >   match f token with
  >   | (_ : (_, _) result) -> ()
  >   | exception Failure message -> Printf.printf "%s: %s\n%!" what message
  > (* The main thread takes the reference. The second thread then enters a
  >    task, and stays in it until the main thread has put the reference
  >    back. *)
  > let put_beside_a_task () =
  >   let r = ok (R.new_ref (nat 0) token) in
  >   let taken = Atomic.make false in
  >   let in_task = Atomic.make false in
  >   let put = Atomic.make false in
  >   let second =
  >     Thread.create
  >       (fun () ->
  >         wait_for taken;
  >         let stay n =
  >           Atomic.set in_task true;
  >           wait_for put;
  >           n
  >         in
  >         ignore
  >           (ok (R.in_task_here (pure stay) (nat 0) token)
  >             : Lean_types.Nat.t))
  >       ()
  >   in
  >   let incr n =
  >     Atomic.set taken true;
  >     wait_for in_task;
  >     nat (int n + 1)
  >   in
  >   attempt "put beside a task" (R.update r (pure incr));
  >   Atomic.set put true;
  >   Thread.join second;
  >   Printf.printf "put beside a task: %d\n%!" (read r)
  > (* The second thread enters a task. The main thread then takes the
  >    reference, and the second thread reads it inside the task. *)
  > let read_inside_a_task () =
  >   let r = ok (R.new_ref (nat 0) token) in
  >   let taken = Atomic.make false in
  >   let in_task = Atomic.make false in
  >   let seen = ref (-1) in
  >   let second =
  >     Thread.create
  >       (fun () ->
  >         let read_taken n =
  >           Atomic.set in_task true;
  >           wait_for taken;
  >           seen := read r;
  >           n
  >         in
  >         ignore
  >           (ok (R.in_task_here (pure read_taken) (nat 0) token)
  >             : Lean_types.Nat.t))
  >       ()
  >   in
  >   wait_for in_task;
  >   let incr n =
  >     Atomic.set taken true;
  >     Thread.delay 0.05;
  >     nat (int n + 1)
  >   in
  >   attempt "read inside a task" (R.update r (pure incr));
  >   Thread.join second;
  >   Printf.printf "read inside a task: %d, then %d\n%!" !seen (read r)
  > (* Both threads add one to the reference [count] times, and give way to each
  >    other inside each modification. The second thread does so inside a task,
  >    or outside any task. *)
  > let count = 2_000
  > let modify_at_once what in_some_task =
  >   let r = ok (R.new_ref (nat 0) token) in
  >   let incr n =
  >     Thread.yield ();
  >     nat (int n + 1)
  >   in
  >   let update () = attempt what (R.update r (pure incr)) in
  >   let second =
  >     Thread.create
  >       (fun () ->
  >         for _ = 1 to count do
  >           match in_some_task with
  >           | None -> update ()
  >           | Some in_some_task ->
  >             let update n =
  >               update ();
  >               n
  >             in
  >             ignore
  >               (ok (in_some_task (pure update) (nat 0) token)
  >                 : Lean_types.Nat.t)
  >         done)
  >       ()
  >   in
  >   for _ = 1 to count do
  >     update ()
  >   done;
  >   Thread.join second;
  >   Printf.printf "%s: %d\n%!" what (read r)
  > (* The main thread redirects its standard output. The second thread then
  >    prints a line. *)
  > let print_beside_a_redirection () =
  >   let redirected = Atomic.make false in
  >   let printed = Atomic.make false in
  >   let second =
  >     Thread.create
  >       (fun () ->
  >         wait_for redirected;
  >         ok (R.say "the second thread prints" token);
  >         Atomic.set printed true)
  >       ()
  >   in
  >   let wait n =
  >     Atomic.set redirected true;
  >     wait_for printed;
  >     n
  >   in
  >   let text = ok (R.captured (pure wait) token) in
  >   Thread.join second;
  >   Printf.printf "captured: %s%!" text
  > let () =
  >   Lean_program.start ();
  >   put_beside_a_task ();
  >   read_inside_a_task ();
  >   print_beside_a_redirection ();
  >   modify_at_once "no task" None;
  >   modify_at_once "a task run where it is created" (Some R.in_task_here);
  >   modify_at_once "a task of the pool" (Some R.in_task)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Threadrefs.lean
  $ ocamlopt_lean -O3 -I _lean -I $threads/byte/.threads.objs/byte \
  >   -I $threads/native/.threadsnat.objs/native -I $threads/native \
  >   unix.cmxa threadsnat.cmxa Threadrefs.cmx threadrefs_client.ml \
  >   -o threadrefs.exe
  $ ./threadrefs.exe
  put beside a task: 1
  read inside a task: 1, then 1
  the second thread prints
  captured: 0
  no task: 4000
  a task run where it is created: 4000
  a task of the pool: 4000

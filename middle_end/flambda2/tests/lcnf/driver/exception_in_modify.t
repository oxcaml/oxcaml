Several domains of an OxCaml client can modify a Lean reference at once.

Lean code compiles IO.Ref.modify to a take and a put, and has no exception
handler. The function that modify applies is a pure function for Lean, and
a pure function does not raise. An OxCaml client asserts this, with the
rest of the meaning of pure, when it names Lean_value.unchecked_pure to
pass the function. The conversion returns the function itself and installs
no handler. The last call of the client breaks the obligation: the
exception passes through the Lean code to the handler of the client. The
reference then stays taken, and a later use of it would wait indefinitely,
so the client does not use it again. Code that may raise is passed as an
action where the Lean type is one: Lean_value.actionN ends the program when
the action raises (see exceptions_of_actions.t).

  $ cat > Raisingmodify.lean <<'END'
  > def newRef (x : Nat) : IO (IO.Ref Nat) := IO.mkRef x
  > def update (r : IO.Ref Nat) (f : Nat → Nat) : IO Unit := r.modify f
  > def read (r : IO.Ref Nat) : IO Nat := r.get
  > /-- Whether a task that reads the reference has finished after a tenth of a
  > second. -/
  > def readSoon (r : IO.Ref Nat) : IO Bool := do
  >   let task ← IO.asTask r.get
  >   IO.sleep 100
  >   IO.hasFinished task
  > def sum (n : Nat) : Nat := (List.range n).foldl (· + ·) 0
  > END
  $ cat > raisingmodify_client.ml <<'END'
  > module R = Raisingmodify
  > let nat = Lean_types.Nat.of_int
  > let token = Lean_value.token
  > let ok = function Ok x -> x | Error _ -> failwith "an IO error"
  > let show r = Lean_types.Nat.to_string (ok (R.read r token))
  > let add k n = Lean_types.Nat.of_int (Lean_types.Nat.to_int n + k)
  > let succ = Lean_value.unchecked_pure (add 1)
  > let raising () = Lean_value.unchecked_pure (fun _ -> failwith "raised")
  > let () =
  >   Lean_program.start ();
  >   let r = ok (R.new_ref (nat 1) token) in
  >   let spawn =
  >     (Domain.spawn [@alert "-unsafe_multidomain" "-use_multicore"])
  >   in
  >   let work () =
  >     for _ = 1 to 5_000 do
  >       ok (R.update r succ token);
  >       if Lean_types.Nat.to_int (R.sum (Lean_types.Nat.of_int 10)) <> 45
  >       then failwith "a wrong sum"
  >     done
  >   in
  >   List.iter Domain.join (List.init 4 (fun _ -> spawn work));
  >   print_endline (show r);
  >   Printf.printf "a reader has finished: %b\n%!" (ok (R.read_soon r token));
  >   (match R.update r (raising ()) token with
  >   | (_ : (_, _) result) -> print_endline "modify: no exception"
  >   | exception Failure message -> Printf.printf "modify: %s\n%!" message)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Raisingmodify.lean

The compiler reports the alerts of Domain.spawn for the client.

  $ ocamlopt_lean -O3 -I _lean Raisingmodify.cmx raisingmodify_client.ml \
  >   -o raisingmodify.exe > link.log 2>&1
  $ ./raisingmodify.exe
  20001
  a reader has finished: true
  modify: raised

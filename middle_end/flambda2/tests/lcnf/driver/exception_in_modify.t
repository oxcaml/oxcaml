Several domains of an OxCaml client can modify a Lean reference at once.
Lean code compiles IO.Ref.modify to a take and a put, and has no exception
handler. An exception of the function that OxCaml code passes to modify
would leave the reference taken, and every later use of it would wait. The
conversion that the client names to pass the function,
Lean_value.unchecked_pure, therefore ends the program when the function
raises. The handler of the client does not run.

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
  >   | exception Failure message -> Printf.printf "modify: %s\n%!" message);
  >   print_endline "the program goes on"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Raisingmodify.lean

The compiler reports the alerts of Domain.spawn for the client. The program
ends in the function that raises, with status 2 and one line on standard
error.

  $ ocamlopt_lean -O3 -I _lean Raisingmodify.cmx raisingmodify_client.ml \
  >   -o raisingmodify.exe > link.log 2>&1
  $ ./raisingmodify.exe 2> raisingmodify.err
  20001
  a reader has finished: true
  [2]
  $ cat raisingmodify.err
  Lean runtime: an OxCaml function called by Lean code raised Failure("raised")

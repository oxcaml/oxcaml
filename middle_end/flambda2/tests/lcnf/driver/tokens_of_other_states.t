OxCaml code runs an action of IO, BaseIO or EIO with () for the token of
the state of IO. It has no token of another state of ST: pure Lean code
runs an action for such a state with a token of its own, and relies on
nothing else running it. The interface gave the token of every state the
type unit in a function that Lean code supplies. OxCaml code then wrote a
reference of the state Unit from an action of IO, between two reads of it
by pure Lean code, which read outside an array. The token of a state other
than that of IO is now a Lean_value.t, also where the state is a type
variable. OxCaml code uses a reference of IO through Lean functions that
are written for the state of IO. A structure whose field takes such a token
is abstract, and is one OxCaml type for a function that is written for the
state of IO and for one that is polymorphic in the state.

  $ cat > Statetable.lean <<'END'
  > def runUnit {α : Type} (act : ST Unit α) : α :=
  >   (act (ST.Internal.Void.mk ())).val
  > def fresh (n : Nat) : ST.Ref Unit Nat := runUnit (ST.mkRef n)
  > def peek (r : ST.Ref Unit Nat) : Nat := runUnit r.get
  > @[noinline] def pick (r : ST.Ref Unit Nat) (xs : Array String)
  >     (h : peek r < xs.size) : String :=
  >   xs[peek r]
  > def lookup (r : ST.Ref Unit Nat) (xs : Array String) (tick : BaseIO Unit) :
  >     BaseIO String := do
  >   if h : peek r < xs.size then
  >     tick
  >     return pick r xs h
  >   else return "none"
  > def names : Array String := #["a", "b", "c", "d"]
  > def bump {σ : Type} (r : ST.Ref σ Nat) : ST σ Unit := r.modify (· + 1)
  > def three : ST Unit Nat := pure 3
  > def newRef : BaseIO (IO.Ref Nat) := IO.mkRef 0
  > def ioBump (r : IO.Ref Nat) : BaseIO Unit := bump r
  > def ioGet (r : IO.Ref Nat) : BaseIO Nat := r.get
  > structure Writer (σ : Type) where
  >   write : ST.Ref σ Nat → Nat → ST σ Unit
  > def writer : Writer IO.RealWorld := ⟨fun r n => r.set (n + 1)⟩
  > def polyWriter {σ : Type} : Writer σ := ⟨fun r n => r.set n⟩
  > def useWriter (w : Writer IO.RealWorld) : BaseIO Nat := do
  >   let r ← IO.mkRef 0
  >   w.write r 42
  >   r.get
  > def ioWrite (w : Writer IO.RealWorld) (r : IO.Ref Nat) : BaseIO Unit :=
  >   w.write r 7
  > END
  $ cat > statetable_values.ml <<'END'
  > module T = Statetable
  > let nat = Lean_types.Nat.of_int
  > let cell = T.fresh (nat 1)
  > END
  $ cat statetable_values.ml - > statetable_client.ml <<'END'
  > let show n = print_endline (Lean_types.Nat.to_string n)
  > let () =
  >   Lean_program.start ();
  >   print_endline (T.lookup cell T.names (fun () -> ()) ());
  >   let r = T.new_ref () in
  >   T.io_bump r ();
  >   show (T.io_get r ());
  >   show (T.use_writer T.writer ());
  >   show (T.use_writer (T.poly_writer ()) ());
  >   T.io_write (T.poly_writer ()) r ();
  >   show (T.io_get r ())
  > END
  $ ocamlopt_lean -O3 -I _lean -c Statetable.lean
  $ ocamlopt_lean -O3 -I _lean Statetable.cmx statetable_client.ml \
  >   -o statetable.exe
  $ ./statetable.exe
  b
  1
  43
  42
  7
  $ while IFS= read -r use; do
  >   { cat statetable_values.ml; echo "let _ = $use"; } \
  >     > statetable_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c statetable_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' \
  >     -e 'Unbound record field' ill_typed.log
  > done <<'END'
  > Init__System__ST.st_prim_ref_set () () cell (nat 9) ()
  > T.bump () cell ()
  > T.bump () (T.new_ref ()) ()
  > T.three ()
  > T.use_writer { T.write = (fun _ _ () -> ()) } ()
  > END
  Init__System__ST.st_prim_ref_set () () cell (nat 9) (): exit 2
  but an expression was expected of type
  T.bump () cell (): exit 2
  but an expression was expected of type
  T.bump () (T.new_ref ()) (): exit 2
  but an expression was expected of type
  T.three (): exit 2
  but an expression was expected of type
  T.use_writer { T.write = (fun _ _ () -> ()) } (): exit 2
  Unbound record field
  $ while IFS= read -r line; do
  >   grep -x -F -e "$line" _lean/Statetable.mli
  > done <<'END'
  > type 's writer
  > val three : Lean_value.unchecked -> Lean_types.Nat.t
  > val writer : Lean_types.Real_world.t writer
  > val poly_writer : unit -> 's writer
  > val use_writer : Lean_types.Real_world.t writer -> unit -> Lean_types.Nat.t
  > END
  type 's writer
  val three : Lean_value.unchecked -> Lean_types.Nat.t
  val writer : Lean_types.Real_world.t writer
  val poly_writer : unit -> 's writer
  val use_writer : Lean_types.Real_world.t writer -> unit -> Lean_types.Nat.t

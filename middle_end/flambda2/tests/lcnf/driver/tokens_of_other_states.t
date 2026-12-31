OxCaml code runs an action of IO, BaseIO or EIO with Lean_value.token for
the token of the state of IO. It has no token of another state of ST: pure
Lean code runs an action for such a state with a token of its own, and
relies on nothing else running it. The interface gave the token of every
state one type in a function that Lean code supplies. OxCaml code then
wrote a reference of the state Unit from an action of IO, between two reads
of it by pure Lean code, which read outside an array. The token of a state
other than that of IO is now a Lean_value.t, also where the state is a type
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
  > let token = Lean_value.token
  > let erased = Lean_value.erased
  > END
  $ cat statetable_values.ml - > statetable_client.ml <<'END'
  > let show n = print_endline (Lean_types.Nat.to_string n)
  > let () =
  >   Lean_program.start ();
  >   let tick = Lean_value.action0 (fun _ -> ()) in
  >   print_endline (T.lookup cell T.names tick token);
  >   let r = T.new_ref token in
  >   T.io_bump r token;
  >   show (T.io_get r token);
  >   show (T.use_writer T.writer token);
  >   show (T.use_writer (T.poly_writer erased) token);
  >   T.io_write (T.poly_writer erased) r token;
  >   show (T.io_get r token)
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
  > Init__System__ST.st_prim_ref_set erased erased cell (nat 9) token
  > T.bump erased cell token
  > T.bump erased (T.new_ref token) token
  > T.three token
  > T.use_writer { T.write = (fun _ _ _ -> ()) } token
  > END
  Init__System__ST.st_prim_ref_set erased erased cell (nat 9) token: exit 2
  but an expression was expected of type
  T.bump erased cell token: exit 2
  but an expression was expected of type
  T.bump erased (T.new_ref token) token: exit 2
  but an expression was expected of type
  T.three token: exit 2
  but an expression was expected of type
  T.use_writer { T.write = (fun _ _ _ -> ()) } token: exit 2
  Unbound record field
  $ while IFS= read -r line; do
  >   grep -x -F -e "$line" _lean/Statetable.mli
  > done <<'END'
  > type 's writer
  > val three : Lean_value.unchecked -> Lean_types.Nat.t
  > val writer : Lean_types.Real_world.t writer
  > val poly_writer : Lean_value.erased -> 's writer
  > END
  type 's writer
  val three : Lean_value.unchecked -> Lean_types.Nat.t
  val writer : Lean_types.Real_world.t writer
  val poly_writer : Lean_value.erased -> 's writer
  $ grep -A 3 -x "val use_writer :" _lean/Statetable.mli
  val use_writer :
    Lean_types.Real_world.t writer ->
    Lean_value.token ->
    Lean_types.Nat.t

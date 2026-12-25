Compiled Lean code relies on a function being pure: it uses a proof about
the result of one call for the result of another. A pure function that
OxCaml code supplies therefore has the type Lean_value.unchecked_pure, and
OxCaml code names the conversion to pass one. Without it, an action of IO
does not pass for a function, and neither does an OxCaml function with a
counter, which made the Lean code read outside an array. An action does not
pass for a function of a Unit with the conversion either, since its token
is not a unit. A function that Lean code supplies is an OxCaml function. An
action that OxCaml code supplies, or a function that returns an action,
such as Nat → IO Unit, has the type Lean_value.actionN, whose conversion
asserts nothing (see functions_that_return_actions.t). An action of ST for
every state is a pure function, since runST runs it as one. So is an action
of ST for a state other than that of IO, which pure Lean code can run with
a token of its own. It takes that token as a Lean_value.t (see
tokens_of_other_states.t). A type with a field whose type contains a
function type is private, and a declared type applied to a function type is
Lean_value.t. This holds in a field too, and for the types of Lean's
libraries whose values can be written: OxCaml code that reads a reference
to a function, or a promise of one, from a record cannot write a function
that is not pure to it through a polymorphic Lean function. An array of
functions is read as it is, since an update returns another array. The
state of IO is a type of its own as a type argument. A structure that
contains an action of IO therefore does not pass where pure Lean code
expects the same structure for the state Unit, whose action it runs with a
token of its own. A structure whose only field is an action of ST for a
state that is a parameter is abstract. OxCaml code passes the value that
Lean code supplies for the state of IO without asserting that an action is
pure.

  $ cat > Purefns.lean <<'END'
  > structure Stable where
  >   query : Unit → String
  >   checked : query () = "1"
  > def check (query : Unit → String) : Option Stable :=
  >   if h : query () = "1" then some ⟨query, h⟩ else none
  > def version (s : Stable) : String := s.query ()
  > initialize current : IO.Ref String ← IO.mkRef "1"
  > def readVersion : BaseIO String := current.get
  > def upgrade : BaseIO Unit := current.set "2"
  > def gather (f : Nat → Nat) (xs : Array String) (n : Nat) : List String :=
  >   if h : ∀ i, i < n → f i < xs.size then
  >     (List.range n).attach.map fun ⟨i, hi⟩ =>
  >       xs[f i]'(h i (List.mem_range.mp hi))
  >   else []
  > def names : Array String := #["a", "b", "c", "d"]
  > def adder (n : Nat) : Nat → Nat := fun x => x + n
  > def compose (f g : Nat → Nat) : Nat → Nat := f ∘ g
  > def each (act : Nat → IO Unit) (n : Nat) : IO Unit :=
  >   (List.range n).forM act
  > def runTwice (act : ∀ σ, ST σ Nat) (xs : Array String) : String :=
  >   if h : runST act < xs.size then xs[runST act] else "none"
  > def withAdder (k : (Nat → Nat) → Nat) : Nat := k (adder 1)
  > def fromIO (act : IO (Nat → Nat)) : IO Nat := do return (← act) 1
  > def fns : List (Nat → Nat) := [adder 1, adder 2]
  > def applyAll (fs : List (Nat → Nat)) (x : Nat) : List Nat := fs.map (· x)
  > structure Handler where
  >   run : Nat → Nat
  >   name : String
  > def handler : Handler := ⟨adder 5, "five"⟩
  > def mkHandler (run : Nat → Nat) (name : String) : Handler := ⟨run, name⟩
  > def Handler.apply (h : Handler) (x : Nat) : Nat := h.run x
  > structure Hook where
  >   act : IO Unit
  >   name : String
  > def mkHook (act : IO Unit) (name : String) : Hook := ⟨act, name⟩
  > def Hook.fire (h : Hook) : IO Unit := h.act
  > structure Named (α : Type) where
  >   name : String
  >   item : α
  > def namedFn : Named (Nat → Nat) := ⟨"named", adder 1⟩
  > def Named.apply (n : Named (Nat → Nat)) (x : Nat) : Nat := n.item x
  > def fnRef : IO (IO.Ref (Nat → Nat)) := IO.mkRef (adder 1)
  > def setRef {α : Type} (r : IO.Ref α) (x : α) : IO Unit := r.set x
  > def runFrom {α : Type} (start : Nat) (act : ST Nat α) : α :=
  >   (act (ST.Internal.Void.mk start)).val
  > def gatherST (act : Nat → ST Nat Nat) (xs : Array String) (n : Nat) :
  >     List String :=
  >   gather (fun i => runFrom 0 (act i)) xs n
  > def runUnit {α : Type} (act : ST Unit α) : α :=
  >   (act (ST.Internal.Void.mk ())).val
  > structure Supply (σ : Type) where
  >   next : Nat → ST σ Nat
  >   title : String
  > def gatherSupply (s : Supply Unit) (xs : Array String) (n : Nat) :
  >     List String :=
  >   gather (fun i => runUnit (s.next i)) xs n
  > def ioSupply (next : Nat → BaseIO Nat) : Supply IO.RealWorld :=
  >   ⟨next, "supply"⟩
  > def Supply.first (s : Supply IO.RealWorld) : BaseIO Nat := s.next 5
  > structure Source (σ : Type) where
  >   next : Nat → ST σ Nat
  > def gatherSource (s : Source Unit) (xs : Array String) (n : Nat) :
  >     List String :=
  >   gather (fun i => runUnit (s.next i)) xs n
  > def ioSource (next : Nat → BaseIO Nat) : Source IO.RealWorld := ⟨next⟩
  > def Source.first (s : Source IO.RealWorld) : BaseIO Nat := s.next 3
  > structure Writer (σ : Type) where
  >   write : ST.Ref σ Nat → Nat → ST σ Unit
  > def writer : Writer IO.RealWorld := ⟨fun r x => r.set x⟩
  > def useWriter (w : Writer IO.RealWorld) : BaseIO Nat := do
  >   let r ← IO.mkRef 0
  >   w.write r 42
  >   r.get
  > def useField (f : IO.Ref Nat → Nat → BaseIO Unit) : BaseIO Nat :=
  >   useWriter ⟨f⟩
  > structure Slot where
  >   cell : IO.Ref (Nat → Nat)
  >   name : String
  > def mkSlot : IO Slot := do return ⟨← IO.mkRef (adder 1), "slot"⟩
  > def Slot.apply (s : Slot) (x : Nat) : IO Nat := do return (← s.cell.get) x
  > structure Pending where
  >   promise : IO.Promise (Nat → Nat)
  >   name : String
  > def mkPending : BaseIO Pending := do return ⟨← IO.Promise.new, "pending"⟩
  > def resolve {α : Type} (p : IO.Promise α) (x : α) : BaseIO Unit :=
  >   p.resolve x
  > structure Table where
  >   cells : Array (Nat → Nat)
  >   name : String
  > def table : Table := ⟨#[adder 1], "table"⟩
  > def Table.apply (t : Table) (x : Nat) : Nat := t.cells[0]! x
  > def setAt {α : Type} (a : Array α) (i : Nat) (x : α) : Array α := a.set! i x
  > END
  $ cat > purefns_values.ml <<'END'
  > module P = Purefns
  > let nat = Lean_types.Nat.of_int
  > let int = Lean_types.Nat.to_int
  > let ok = function Ok x -> x | Error _ -> failwith "error"
  > let calls = ref 0
  > let counter _ =
  >   incr calls;
  >   nat (if !calls <= 3 then 0 else 1_000_000)
  > let st_counter i _ = counter i
  > let pure = Lean_value.unchecked_pure
  > let action0 = Lean_value.action0
  > let action1 = Lean_value.action1
  > let token = Lean_value.token
  > let erased = Lean_value.erased
  > END
  $ cat purefns_values.ml - > purefns_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   print_endline
  >     (String.concat ","
  >        (P.gather (pure (fun i -> nat (int i mod 4))) P.names (nat 6)));
  >   (match P.check (pure (fun () -> "1")) with
  >    | Some stable ->
  >      P.upgrade token;
  >      print_endline (P.version stable)
  >    | None -> print_endline "none");
  >   print_endline (P.read_version token);
  >   Printf.printf "%d\n" (int (P.adder (nat 1) (nat 2)));
  >   let double x = nat (2 * int x) in
  >   Printf.printf "%d\n"
  >     (int (P.compose (pure (P.adder (nat 1))) (pure double) (nat 5)));
  >   let seen = ref 0 in
  >   let add n _ =
  >     seen := !seen + int n;
  >     Ok ()
  >   in
  >   ok (P.each (action1 add) (nat 4) token);
  >   Printf.printf "%d\n" !seen;
  >   print_endline (P.run_twice (pure (fun _ _ -> nat 1)) P.names);
  >   Printf.printf "%d\n"
  >     (int (P.with_adder (pure (fun add -> add (nat 41)))));
  >   Printf.printf "%d\n"
  >     (int
  >        (ok
  >           (P.from_io
  >              (action0 (fun _ -> Ok (pure (P.adder (nat 2)))))
  >              token)));
  >   print_endline
  >     (String.concat ","
  >        (List.map
  >           (fun n -> string_of_int (int n))
  >           (P.apply_all (List.map pure P.fns) (nat 10))));
  >   Printf.printf "%s %d\n" P.handler.name (int (P.handler.run (nat 1)));
  >   Printf.printf "%d\n"
  >     (int (P.handler_apply (P.mk_handler (pure (fun x -> x)) "id") (nat 7)));
  >   ok (P.hook_fire (P.mk_hook (action0 (add (nat 9))) "hook") token);
  >   Printf.printf "%d\n" !seen;
  >   Printf.printf "%d\n"
  >     (int (P.named_apply (Lean_value.unchecked P.named_fn) (nat 1)));
  >   print_endline
  >     (String.concat ","
  >        (P.gather_st (pure (fun i _ -> nat (int i mod 4))) P.names (nat 2)));
  >   let slot = ok (P.mk_slot token) in
  >   Printf.printf "%s %d\n" slot.name
  >     (int (ok (P.slot_apply slot (nat 1) token)));
  >   ignore (P.set_at erased P.table.cells (nat 0) counter);
  >   Printf.printf "%d\n" (int (P.table_apply P.table (nat 1)));
  >   Printf.printf "%d\n"
  >     (int (P.supply_first (P.io_supply (action1 (fun i _ -> i))) token));
  >   Printf.printf "%d\n"
  >     (int (P.source_first (P.io_source (action1 (fun i _ -> i))) token));
  >   Printf.printf "%d\n" (int (P.use_writer P.writer token))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Purefns.lean
  $ ocamlopt_lean -O3 -I _lean Purefns.cmx purefns_client.ml -o purefns.exe
  $ ./purefns.exe
  a,b,c,d,a,b
  1
  2
  3
  11
  6
  b
  42
  3
  11,12
  five 6
  7
  15
  2
  a,b
  slot 2
  2
  5
  3
  42
  $ while IFS= read -r use; do
  >   { cat purefns_values.ml; echo "let _ = $use"; } \
  >     > purefns_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c purefns_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' \
  >     -e 'This expression should not be a function' \
  >     -e 'Cannot create values of the private type' \
  >     -e 'Unbound record field' ill_typed.log
  > done <<'END'
  > P.check P.read_version
  > P.check (pure P.read_version)
  > P.gather counter P.names (nat 3)
  > P.compose (P.adder (nat 1)) (P.adder (nat 2))
  > P.run_twice (fun _ -> counter) P.names
  > P.with_adder (fun add -> add (nat 1))
  > P.from_io (action0 (fun _ -> Ok (P.adder (nat 2))))
  > P.each (pure st_counter) (nat 4) token
  > P.hook_fire { P.act = (fun _ -> Ok ()); name = "hook" } token
  > P.apply_all P.fns (nat 1)
  > P.mk_handler counter "counter"
  > P.handler_apply { P.run = counter; name = "counter" } (nat 1)
  > P.named_apply { P.name = "counter"; item = counter } (nat 1)
  > P.named_apply P.named_fn (nat 1)
  > P.set_ref erased (ok (P.fn_ref token)) counter
  > P.gather_st st_counter P.names (nat 3)
  > P.gather_supply (P.io_supply (action1 st_counter)) P.names (nat 3)
  > P.gather_source (P.io_source (action1 st_counter)) P.names (nat 3)
  > P.use_writer { P.write = (fun _ _ _ -> ()) } token
  > P.set_ref erased (ok (P.mk_slot token)).P.cell counter
  > P.resolve erased (P.mk_pending token).P.promise counter token
  > { P.table with cells = P.set_at erased P.table.cells (nat 0) counter }
  > END
  P.check P.read_version: exit 2
  but an expression was expected of type
  P.check (pure P.read_version): exit 2
  but an expression was expected of type
  P.gather counter P.names (nat 3): exit 2
  but an expression was expected of type
  P.compose (P.adder (nat 1)) (P.adder (nat 2)): exit 2
  but an expression was expected of type
  P.run_twice (fun _ -> counter) P.names: exit 2
  This expression should not be a function
  P.with_adder (fun add -> add (nat 1)): exit 2
  This expression should not be a function
  P.from_io (action0 (fun _ -> Ok (P.adder (nat 2)))): exit 2
  but an expression was expected of type
  P.each (pure st_counter) (nat 4) token: exit 2
  but an expression was expected of type
  P.hook_fire { P.act = (fun _ -> Ok ()); name = "hook" } token: exit 2
  Cannot create values of the private type
  P.apply_all P.fns (nat 1): exit 2
  but an expression was expected of type
  P.mk_handler counter "counter": exit 2
  but an expression was expected of type
  P.handler_apply { P.run = counter; name = "counter" } (nat 1): exit 2
  Cannot create values of the private type
  P.named_apply { P.name = "counter"; item = counter } (nat 1): exit 2
  but an expression was expected of type
  P.named_apply P.named_fn (nat 1): exit 2
  but an expression was expected of type
  P.set_ref erased (ok (P.fn_ref token)) counter: exit 2
  but an expression was expected of type
  P.gather_st st_counter P.names (nat 3): exit 2
  but an expression was expected of type
  P.gather_supply (P.io_supply (action1 st_counter)) P.names (nat 3): exit 2
  but an expression was expected of type
  P.gather_source (P.io_source (action1 st_counter)) P.names (nat 3): exit 2
  but an expression was expected of type
  P.use_writer { P.write = (fun _ _ _ -> ()) } token: exit 2
  Unbound record field
  P.set_ref erased (ok (P.mk_slot token)).P.cell counter: exit 2
  but an expression was expected of type
  P.resolve erased (P.mk_pending token).P.promise counter token: exit 2
  but an expression was expected of type
  { P.table with cells = P.set_at erased P.table.cells (nat 0) counter }: exit 2
  Cannot create values of the private type
  $ while IFS= read -r line; do
  >   grep -x -F -e "$line" _lean/Purefns.mli
  > done <<'END'
  > val check : (unit -> string) Lean_value.unchecked_pure -> stable option
  > val read_version : Lean_value.token -> string
  > val adder : Lean_types.Nat.t -> Lean_types.Nat.t -> Lean_types.Nat.t
  > type handler = private {
  > val named_fn : Lean_value.t
  > val writer : Lean_types.Real_world.t writer
  >   cell : Lean_value.t;
  >   promise : Lean_value.t;
  >   cells : (Lean_types.Nat.t -> Lean_types.Nat.t) Lean_types.Array.t;
  > END
  val check : (unit -> string) Lean_value.unchecked_pure -> stable option
  val read_version : Lean_value.token -> string
  val adder : Lean_types.Nat.t -> Lean_types.Nat.t -> Lean_types.Nat.t
  type handler = private {
  val named_fn : Lean_value.t
  val writer : Lean_types.Real_world.t writer
    cell : Lean_value.t;
    promise : Lean_value.t;
    cells : (Lean_types.Nat.t -> Lean_types.Nat.t) Lean_types.Array.t;
  $ for use in supply_first source_first use_writer; do
  >   grep -A 3 -x "val $use :" _lean/Purefns.mli
  > done
  val supply_first :
    Lean_types.Real_world.t supply ->
    Lean_value.token ->
    Lean_types.Nat.t
  val source_first :
    Lean_types.Real_world.t source ->
    Lean_value.token ->
    Lean_types.Nat.t
  val use_writer :
    Lean_types.Real_world.t writer ->
    Lean_value.token ->
    Lean_types.Nat.t

The conversion of a pure function returns the function itself. It once
returned a wrapper that ended the program if the function raised, and that
wrapped in the same way each function that an application returned. The
wrapper could not tell a later stage of a function of the client from a
value of a type variable. lift below applies the identity of the client to
a value x of the type α, and the client passes an OxCaml function as x.
That function came back wrapped. A function of an unboxed pair then ended
the program with a segmentation fault, and an exception that the client
meant to catch ended the program. Both functions come back as they were.

  $ cat > Lifted.lean <<'END'
  > def lift {α : Type} (x : α) (f : α → α) : α := f x
  > END
  $ cat > lifted_pairs.ml <<'END'
  > let choose #(x, y) = if y = 100 then x else 0
  > let () =
  >   let id = Lean_value.unchecked_pure Fun.id in
  >   let copied = Lifted.lift Lean_value.erased choose id in
  >   Printf.printf "before: %d; after: %d\n" (choose #(3, 100))
  >     (copied #(3, 100))
  > END
  $ cat > lifted_parse.ml <<'END'
  > let () =
  >   let id = Lean_value.unchecked_pure Fun.id in
  >   let parse = Lifted.lift Lean_value.erased int_of_string id in
  >   print_endline "Lean returned";
  >   try print_int (parse "invalid")
  >   with Failure _ -> print_endline "bad input"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Lifted.lean
  $ for client in lifted_pairs lifted_parse; do
  >   ocamlopt_lean -O3 -I _lean Lifted.cmx $client.ml -o $client.exe
  >   ./$client.exe
  >   echo "$client: status $?"
  > done
  before: 3; after: 3
  lifted_pairs: status 0
  Lean returned
  bad input
  lifted_parse: status 0

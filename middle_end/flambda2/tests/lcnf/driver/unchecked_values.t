A value whose Lean type has no OxCaml type is a Lean_value.t where Lean
code supplies it, and a Lean_value.unchecked where OxCaml code supplies it:
as an argument of a Lean function, as the result of a function that OxCaml
code passes, and inside a tuple, a list, an option, an array or a result of
IO in such a position. Compiled Lean code relies on the Lean type of such a
value. OxCaml code that passes one therefore names the conversion
Lean_value.unchecked, and without it a Fin 9 does not pass for a Fin 3. A
declared type applied to such a type is Lean_value.t as a whole. OxCaml
code can then not write a Fin 9 to a reference to a Fin 3 through a
polymorphic Lean function.

  $ cat > Unchecked.lean <<'END'
  > def small : Fin 3 := 2
  > def big : Fin 9 := 7
  > def pick (i : Fin 3) : String := #["x", "y", "z"][i]
  > def pickWith (f : Nat → Fin 3) : String := pick (f 1)
  > def withBig (f : Fin 9 → String) : String := f big
  > def picker (n : Nat) : Fin 3 → String := fun i => pick i ++ toString n
  > def twice (k : (Fin 3 → String) → String) : String := k pick ++ k pick
  > def smalls : List (Fin 3) := [0, 1]
  > def pickAll (l : List (Fin 3)) : String := String.join (l.map pick)
  > def pickSome (o : Option (Fin 3)) : String := (o.map pick).getD "none"
  > def pickPair (p : Fin 3 × Nat) : String := pick p.1 ++ toString p.2
  > def smallArray : Array (Fin 3) := #[1, 2]
  > def pickArray (a : Array (Fin 3)) : String :=
  >   String.join (a.toList.map pick)
  > def smallIO : IO (Fin 3) := pure 1
  > def pickIO (act : IO (Fin 3)) : IO String := do return pick (← act)
  > def smallThunk : Thunk (Fin 3) := Thunk.mk fun _ => 1
  > def pickThunk (t : Thunk (Fin 3)) : String := pick t.get
  > def mapThunk {α β : Type} (f : α → β) (t : Thunk α) : Thunk β := t.map f
  > structure Named (α : Type) where
  >   name : String
  >   item : α
  > def namedSmall : Named (Fin 3) := ⟨"small", 1⟩
  > def Named.pick (n : Named (Fin 3)) : String := n.name ++ _root_.pick n.item
  > def Named.get {α : Type} (n : Named α) : α := n.item
  > def smallRef : IO (IO.Ref (Fin 3)) := IO.mkRef 2
  > def setRef {α : Type} (r : IO.Ref α) (x : α) : IO Unit := r.set x
  > def pickRef (r : IO.Ref (Fin 3)) : IO String := do return pick (← r.get)
  > structure Handler (α : Type) where
  >   run : α → String
  >   name : String
  > def handler : Handler (Fin 3) := ⟨pick, "pick"⟩
  > def upper (name : String) : Handler String := ⟨String.toUpper, name⟩
  > def Handler.apply {α : Type} (h : Handler α) (x : α) : String := h.run x
  > structure Wrapper (α : Type) where
  >   items : List α
  > def wrapper : Wrapper (Fin 3) := ⟨[1, 2]⟩
  > def Wrapper.pick (w : Wrapper (Fin 3)) : String := pickAll w.items
  > structure Tied (b : Bool) where
  >   T : Type
  >   h : T = if b then Nat else String
  >   x : T
  > def tied : Tied false := ⟨String, rfl, "five"⟩
  > def Tied.get (t : Tied true) : Nat := cast t.h t.x
  > END
  $ cat > unchecked_values.ml <<'END'
  > module U = Unchecked
  > let nat = Lean_types.Nat.of_int
  > let ok = function Ok x -> x | Error _ -> failwith "error"
  > let token = Lean_value.token
  > let erased = Lean_value.erased
  > let cell = ok (U.small_ref token)
  > let pure = Lean_value.unchecked_pure
  > END
  $ cat unchecked_values.ml - > unchecked_client.ml <<'END'
  > let pass = Lean_value.unchecked
  > let () =
  >   Lean_program.start ();
  >   print_endline (U.pick (pass U.small));
  >   print_endline (U.pick_with (pure (fun _ -> pass U.small)));
  >   print_endline (U.with_big (pure (fun _ -> "big")));
  >   print_endline (U.picker (nat 1) (pass U.small));
  >   print_endline (U.twice (pure (fun pick -> pick (pass U.small))));
  >   print_endline (U.pick_all (List.map pass U.smalls));
  >   print_endline (U.pick_some (Some (pass U.small)));
  >   print_endline (U.pick_pair (pass U.small, nat 1));
  >   print_endline
  >     (U.pick_array
  >        (Lean_types.Array.of_list
  >           (List.map pass (Lean_types.Array.to_list U.small_array))));
  >   print_endline
  >     (ok
  >        (U.pick_io
  >           (Lean_value.action0 (fun w -> Result.map pass (U.small_io w)))
  >           token));
  >   print_endline
  >     (U.pick_thunk (U.map_thunk erased erased (pure pass) U.small_thunk));
  >   print_endline (U.named_pick (pass U.named_small));
  >   print_endline (U.named_get erased { U.name = "own"; item = "item" });
  >   print_endline (ok (U.pick_ref (pass cell) token));
  >   print_endline (U.handler_apply erased (U.upper "up") "up");
  >   print_endline (U.wrapper_pick (List.map pass U.wrapper))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Unchecked.lean
  $ ocamlopt_lean -O3 -I _lean Unchecked.cmx unchecked_client.ml \
  >   -o unchecked.exe
  $ ./unchecked.exe
  z
  z
  big
  z1
  zz
  xy
  z
  z1
  yz
  y
  y
  smally
  item
  z
  UP
  yz
  $ while IFS= read -r use; do
  >   { cat unchecked_values.ml; echo "let _ = $use"; } \
  >     > unchecked_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c unchecked_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' ill_typed.log
  > done <<'END'
  > U.pick U.big
  > U.pick U.small
  > U.pick_with (pure (fun _ -> U.small))
  > U.with_big (pure U.pick)
  > U.picker (nat 1) U.small
  > U.twice (pure (fun pick -> pick U.small))
  > U.pick_all U.smalls
  > U.pick_some (Some U.small)
  > U.pick_pair (U.small, nat 1)
  > U.pick_array U.small_array
  > U.pick_io U.small_io
  > U.pick_thunk U.small_thunk
  > U.named_pick U.named_small
  > U.named_get erased U.named_small
  > U.pick_ref cell
  > U.set_ref erased cell U.big
  > U.handler_apply erased U.handler U.big
  > U.wrapper_pick U.wrapper
  > U.tied_get U.tied
  > END
  U.pick U.big: exit 2
  but an expression was expected of type
  U.pick U.small: exit 2
  but an expression was expected of type
  U.pick_with (pure (fun _ -> U.small)): exit 2
  but an expression was expected of type
  U.with_big (pure U.pick): exit 2
  but an expression was expected of type
  U.picker (nat 1) U.small: exit 2
  but an expression was expected of type
  U.twice (pure (fun pick -> pick U.small)): exit 2
  but an expression was expected of type
  U.pick_all U.smalls: exit 2
  but an expression was expected of type
  U.pick_some (Some U.small): exit 2
  but an expression was expected of type
  U.pick_pair (U.small, nat 1): exit 2
  but an expression was expected of type
  U.pick_array U.small_array: exit 2
  but an expression was expected of type
  U.pick_io U.small_io: exit 2
  but an expression was expected of type
  U.pick_thunk U.small_thunk: exit 2
  but an expression was expected of type
  U.named_pick U.named_small: exit 2
  but an expression was expected of type
  U.named_get erased U.named_small: exit 2
  but an expression was expected of type
  U.pick_ref cell: exit 2
  but an expression was expected of type
  U.set_ref erased cell U.big: exit 2
  but an expression was expected of type
  U.handler_apply erased U.handler U.big: exit 2
  but an expression was expected of type
  U.wrapper_pick U.wrapper: exit 2
  but an expression was expected of type
  U.tied_get U.tied: exit 2
  but an expression was expected of type
  $ while IFS= read -r line; do
  >   grep -x -F -e "$line" _lean/Unchecked.mli
  > done <<'END'
  > val small : Lean_value.t
  > val pick : Lean_value.unchecked -> string
  > val with_big : (Lean_value.t -> string) Lean_value.unchecked_pure -> string
  > val picker : Lean_types.Nat.t -> Lean_value.unchecked -> string
  >   ((Lean_value.unchecked -> string) -> string) Lean_value.unchecked_pure ->
  > val smalls : Lean_value.t list
  > val pick_all : Lean_value.unchecked list -> string
  > val small_thunk : Lean_value.t Lean_types.Thunk.t
  > val named_small : Lean_value.t
  > val named_pick : Lean_value.unchecked -> string
  > val handler : Lean_value.t
  > val wrapper : Lean_value.t list
  > END
  val small : Lean_value.t
  val pick : Lean_value.unchecked -> string
  val with_big : (Lean_value.t -> string) Lean_value.unchecked_pure -> string
  val picker : Lean_types.Nat.t -> Lean_value.unchecked -> string
    ((Lean_value.unchecked -> string) -> string) Lean_value.unchecked_pure ->
  val smalls : Lean_value.t list
  val pick_all : Lean_value.unchecked list -> string
  val small_thunk : Lean_value.t Lean_types.Thunk.t
  val named_small : Lean_value.t
  val named_pick : Lean_value.unchecked -> string
  val handler : Lean_value.t
  val wrapper : Lean_value.t list

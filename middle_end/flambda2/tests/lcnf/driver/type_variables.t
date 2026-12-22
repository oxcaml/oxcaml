The interface of a Lean module relates the type variables of a declaration
as its Lean type does. Where part of a Lean type has no OxCaml type, a
type variable that occurs in it is Lean_value.t elsewhere in the
declaration, and a type that does not determine one of its parameters is
abstract.
OxCaml code that reads a value at a type other than its own, through a
reference, an indexed family or a phantom parameter, is therefore ill
typed. A hash map has parameters that are instances, and a structure can
have a parameter that is a family of types. Such a type has no OxCaml type
(see value_parameters.t), so its values are Lean_value.t, as are the
type variables of the functions that take them. The ordinary polymorphic
declarations remain usable.

  $ cat > Typevars.lean <<'END'
  > import Std.Data.HashMap
  > 
  > def table : Std.HashMap String Nat :=
  >   Std.HashMap.ofList [("a", 1), ("b", 2)]
  > 
  > def lookup {α β : Type} [BEq α] [Hashable α] (m : Std.HashMap α β) (k : α) :
  >     Option β :=
  >   m[k]?
  > 
  > def find (k : String) : Option Nat := lookup table k
  > 
  > def stringEq (a b : String) : Bool := a == b
  > 
  > def stringHash (s : String) : UInt64 := hash s
  > 
  > def mapList {α β : Type} (f : α → β) (l : List α) : List β := l.map f
  > 
  > def newRef (n : Nat) : IO (IO.Ref Nat) := IO.mkRef n
  > 
  > def readRef {α : Type} (r : IO.Ref α) : IO α := r.get
  > 
  > inductive Term : Type → Type 1 where
  >   | lit : Nat → Term Nat
  >   | pair : Term α → Term β → Term (α × β)
  > 
  > def Term.eval : Term α → α
  >   | .lit n => n
  >   | .pair a b => (a.eval, b.eval)
  > 
  > def term : Term (Nat × Nat) := .pair (.lit 1) (.lit 2)
  > 
  > structure Held (m : Type → Type) (α : Type) where
  >   val : m α
  >   count : Nat
  > 
  > def held : Held Option Nat := ⟨some 3, 4⟩
  > 
  > def Held.get {α : Type} (h : Held Option α) : Option α := h.val
  > 
  > structure Tagged (α : Type) where
  >   id : Nat
  > 
  > def tagged (α : Type) (n : Nat) : Tagged α := ⟨n⟩
  > 
  > def Tagged.same {α : Type} (a b : Tagged α) : Bool := a.id == b.id
  > END
  $ cat > typevars_values.ml <<'END'
  > module T = Typevars
  > 
  > let nat = Lean_types.Nat.of_int
  > 
  > let token = Lean_value.token
  > 
  > let erased = Lean_value.erased
  > 
  > let found = T.find "b"
  > 
  > let cell =
  >   match T.new_ref (nat 5) token with Ok r -> r | Error _ -> assert false
  > 
  > let read = T.read_ref erased cell token
  > 
  > let first : string T.tagged = T.tagged erased (nat 1)
  > END
  $ cat typevars_values.ml - > typevars_client.ml <<'END'
  > 
  > let show n = Lean_types.Nat.to_string n
  > 
  > let () =
  >   Lean_program.start ();
  >   (match found with
  >    | Some n -> print_endline (show n)
  >    | None -> print_endline "none");
  >   (match read with
  >    | Ok n -> print_endline (show n)
  >    | Error _ -> print_endline "error");
  >   print_endline
  >     (String.concat " "
  >        (T.map_list erased erased
  >           (Lean_value.unchecked_pure show)
  >           [nat 6; nat 7]));
  >   Printf.printf "%b\n"
  >     (T.tagged_same erased first (T.tagged erased (nat 1)))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Typevars.lean
  $ ocamlopt_lean -O3 -I _lean Typevars.cmx typevars_client.ml -o typevars.exe
  $ ./typevars.exe
  2
  5
  6 7
  true
  $ while IFS= read -r use; do
  >   { cat typevars_values.ml; echo "let _ = $use"; } > typevars_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c typevars_ill_typed.ml > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o 'but an expression was expected of type' ill_typed.log
  > done <<'END'
  > (found : string option)
  > (read : (string, Init__System__IOError.io_error) result)
  > (T.term_eval erased T.term : string)
  > (T.held_get erased T.held : string option)
  > T.tagged_same erased first (T.tagged erased (nat 1) : int T.tagged)
  > T.lookup erased erased T.string_eq T.string_hash T.table "b"
  > END
  (found : string option): exit 2
  but an expression was expected of type
  (read : (string, Init__System__IOError.io_error) result): exit 2
  but an expression was expected of type
  (T.term_eval erased T.term : string): exit 2
  but an expression was expected of type
  (T.held_get erased T.held : string option): exit 2
  but an expression was expected of type
  T.tagged_same erased first (T.tagged erased (nat 1) : int T.tagged): exit 2
  but an expression was expected of type
  T.lookup erased erased T.string_eq T.string_hash T.table "b": exit 2
  but an expression was expected of type
  $ echo 'let _ = { Typevars.val_ = Typevars.held; count = 1 }' \
  >   > typevars_ill_typed.ml
  $ ocamlopt_lean -O3 -I _lean -c typevars_ill_typed.ml > ill_typed.log 2>&1
  [2]
  $ grep -o 'Unbound record field' ill_typed.log
  Unbound record field
  $ for use in table held; do
  >   grep -x "val $use : Lean_value.t" _lean/Typevars.mli
  > done
  val table : Lean_value.t
  val held : Lean_value.t

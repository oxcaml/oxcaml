Lean represents a structure that has one field at run time by that field.
Its OxCaml type is a record or a variant with the attribute @@unboxed,
which has that representation and is a type of its own: OxCaml code builds
and reads it, and it is not the type of the field. An abstract type applied
to one such structure is therefore not the same type applied to another,
nor applied to the type of the field. This holds for a field that is a
number, a structure of the same kind or a type parameter, and for a type of
another module. A field that is an integer of at most 32 bits has the
checked type of that integer. Where Lean stores such a structure unboxed in
a field of another type, that type is private and the field contains the
stored number. A structure that has a parameter that is not a type is
Lean_value.t. Where the type of the field contains the type of a pure
function or Lean_value.t, as for a class with one method, the structure is
the type of the field in the type of a value. OxCaml code then names a
conversion to supply it, its declaration is private, and an abstract type
applied to it is Lean_value.t. This holds whatever the arguments: a field
of type Nat → α is a pure function at the argument BaseIO Nat as well,
where it returns an action (see functions_that_return_actions.t). The same
holds for such a structure inside the field of another one: a structure of
a structure of a function is a function, and a structure of a list of
structures of a function is a list of functions. The translation of such
structures nested in each other takes a time that is proportional to the
depth.

  $ cat > Onefield.lean <<'END'
  > structure Department where
  >   name : String
  >   deriving Inhabited
  > structure Office where
  >   name : String
  >   deriving Inhabited
  > structure Key (α : Type) where
  >   private mk ::
  >   index : Nat
  > def departments : Array Department := #[⟨"Shipping"⟩, ⟨"Accounts"⟩]
  > def offices : Array Office := #[⟨"London"⟩]
  > def accounts : Key Department := ⟨1⟩
  > def london : Key Office := ⟨0⟩
  > def departmentName (key : Key Department) : String :=
  >   departments[key.index]!.name
  > def officeName (key : Key Office) : String := offices[key.index]!.name
  > def Department.shout (d : Department) : String := d.name ++ "!"
  > structure Meters where
  >   val : Float
  > def Meters.double (m : Meters) : Meters := ⟨m.val * 2⟩
  > structure Run where
  >   dist : Meters
  > def Run.next (r : Run) : Run := ⟨⟨r.dist.val + 1⟩⟩
  > structure Stamp where
  >   time : UInt64
  > def Stamp.next (s : Stamp) : Stamp := ⟨s.time + 1⟩
  > structure Box (α : Type) where
  >   item : α
  > def Box.get {α : Type} (b : Box α) : α := b.item
  > def boxed : Box Float := ⟨2.5⟩
  > def boxKey : Key (Box String) := ⟨1⟩
  > def Box.sum (b : Box Float) (c : Box (Box Nat)) : Float :=
  >   b.item + c.item.item.toFloat
  > inductive Wrap where
  >   | mk (s : String)
  > def wrap : Wrap := .mk "wrapped"
  > def Wrap.length : Wrap → Nat
  >   | .mk s => s.length
  > class Describe (α : Type) where
  >   describe : α → String
  > def describeAll {α : Type} [Describe α] (l : List α) : String :=
  >   ", ".intercalate (l.map Describe.describe)
  > def describeNat : Describe Nat := ⟨fun n => s!"#{n}"⟩
  > structure Callback (α : Type) where
  >   run : Nat → α
  > def mkCallback (f : Nat → BaseIO Nat) : Callback (BaseIO Nat) := ⟨f⟩
  > def Callback.call (c : Callback (BaseIO Nat)) : BaseIO Nat := c.run 41
  > def describeKey : Key (Describe Nat) := ⟨0⟩
  > def applyBox (b : Box (Nat → Nat)) (n : Nat) : Nat := b.item n
  > def boxedFin : Box (Fin 3) := ⟨2⟩
  > def Box.fin (b : Box (Fin 3)) : Nat := b.item
  > def finKey : Key (Box (Fin 3)) := ⟨0⟩
  > structure Level where
  >   n : UInt8
  > def Level.up (l : Level) : Level := ⟨l.n + 1⟩
  > structure Temp where
  >   deg : Int8
  > def Temp.colder (t : Temp) : Temp := ⟨t.deg - 1⟩
  > structure Reading where
  >   temp : Temp
  >   level : Level
  >   name : String
  > def reading : Reading := ⟨⟨-2⟩, ⟨9⟩, "reading"⟩
  > structure Single (wide : Bool) where
  >   payload : if wide then Nat else String
  > def single : Single true := ⟨(3 : Nat)⟩
  > def Single.text (s : Single false) : String := s.payload
  > def signed (x : Int64) : Int64 := x - 3
  > def Nested : Type :=
  >   Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box
  >   (Box (Box (Box (Box (Box (Box (Box (Box (Box Nat)))))))))))))))))))))))
  > def nested (x : Nested) : Nested := x
  > structure Adapters (α : Type) where
  >   handlers : List (Box α)
  > abbrev Render := String → String
  > def adapters : Adapters Render := ⟨[⟨fun s => s ++ "!"⟩]⟩
  > def render (a : Adapters Render) : List String :=
  >   a.handlers.map (fun b => b.item "hello")
  > structure Wrap2 (α : Type) where
  >   box : Box α
  > def wrapFn : Wrap2 (Nat → Nat) := ⟨⟨Nat.succ⟩⟩
  > def applyWrap (w : Wrap2 (Nat → Nat)) (n : Nat) : Nat := w.box.item n
  > END
  $ cat > Onefielduser.lean <<'END'
  > import Onefield
  > def home : Department := ⟨"Home"⟩
  > def homeKey : Key Department := accounts
  > def keyOfBox : Key (Box String) := boxKey
  > END
  $ cat > onefield_values.ml <<'END'
  > module O = Onefield
  > let nat = Lean_types.Nat.of_int
  > let sales : O.department = { name = "Sales" }
  > let length = { O.val_ = 1.5 }
  > let boxed_nat = { O.item = { O.item = nat 2 } }
  > let show = Lean_types.Nat.to_string
  > let succ n = nat (Lean_types.Nat.to_int n + 1)
  > let token = Lean_value.token
  > let erased = Lean_value.erased
  > let succ_io n (_ : Lean_value.token) = succ n
  > let made = O.mk_callback (Lean_value.unchecked_pure succ_io)
  > external tag : int# -> int = "%tag_int"
  > END
  $ cat onefield_values.ml - > onefield_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   print_endline (O.office_name O.london);
  >   print_endline (O.department_name O.accounts);
  >   print_endline (O.department_name Onefielduser.home_key);
  >   print_endline (O.department_shout sales);
  >   print_endline (O.department_shout Onefielduser.home);
  >   Printf.printf "%g\n" (O.meters_double length).O.val_;
  >   Printf.printf "%g\n" (O.run_next { O.dist = length }).O.dist.O.val_;
  >   Printf.printf "%Ld\n" (O.stamp_next { O.time = 7L }).O.time;
  >   print_endline (O.box_get erased { O.item = "boxed" });
  >   Printf.printf "%g\n" (O.box_get erased O.boxed);
  >   Printf.printf "%g\n" (O.box_sum { O.item = 0.5 } boxed_nat);
  >   (match O.wrap with O.Mk s -> print_endline s);
  >   print_endline (Lean_types.Nat.to_string (O.wrap_length (O.Mk "four")));
  >   print_endline
  >     (O.describe_all erased
  >        (Lean_value.unchecked_pure string_of_int)
  >        [1; 2]);
  >   print_endline (O.describe_nat (nat 7));
  >   print_endline
  >     (show
  >        (O.callback_call
  >           (Lean_value.unchecked_pure
  >              (O.mk_callback
  >                 (Lean_value.unchecked_pure (fun n _ -> succ n))))
  >           token));
  >   print_endline
  >     (show (O.apply_box (Lean_value.unchecked_pure succ) (nat 5)));
  >   print_endline (show (O.box_fin (Lean_value.unchecked O.boxed_fin)));
  >   Printf.printf "%d\n"
  >     (Lean_types.Uint8.to_int
  >        (O.level_up { O.n = Lean_types.Uint8.of_int 255 }).O.n);
  >   Printf.printf "%d\n"
  >     (Lean_types.Int8.to_int
  >        (O.temp_colder { O.deg = Lean_types.Int8.of_int (-1) }).O.deg);
  >   Printf.printf "%s %d %d\n" O.reading.name (tag O.reading.temp)
  >     (tag O.reading.level);
  >   Printf.printf "%Ld\n"
  >     (O.signed { Init__Data__SInt__Basic.to_uint64 = 5L })
  >       .Init__Data__SInt__Basic.to_uint64;
  >   List.iter (fun f -> print_endline (f "hello")) O.adapters;
  >   print_endline
  >     (String.concat ","
  >        (O.render (List.map Lean_value.unchecked_pure O.adapters)));
  >   print_endline (show (O.wrap_fn (nat 41)));
  >   print_endline
  >     (show (O.apply_wrap (Lean_value.unchecked_pure O.wrap_fn) (nat 41)))
  > END

Lean prints a warning about a definition of Onefield.lean.

  $ ocamlopt_lean -O3 -I _lean -c Onefield.lean Onefielduser.lean \
  >   > compile.log 2>&1
  $ ocamlopt_lean -O3 -I _lean Onefield.cmx Onefielduser.cmx \
  >   onefield_client.ml -o onefield.exe
  $ ./onefield.exe
  London
  Accounts
  Accounts
  Sales!
  Home!
  3
  2.5
  8
  boxed
  2.5
  2.5
  wrapped
  4
  1, 2
  #7
  42
  6
  2
  0
  -2
  reading 254 9
  2
  hello!
  hello!
  42
  42
  $ while IFS= read -r use; do
  >   { cat onefield_values.ml; echo "let _ = $use"; } \
  >     > onefield_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c onefield_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' \
  >     -e 'This expression should not be a function' \
  >     -e 'Cannot create values of the private type' ill_typed.log
  > done <<'END'
  > O.office_name O.accounts
  > O.department_name O.london
  > (O.accounts : string O.key)
  > O.office_name Onefielduser.home_key
  > (Onefielduser.key_of_box : string O.key)
  > O.department_shout "Sales"
  > O.department_shout ({ O.name = "Sales" } : O.office)
  > O.meters_double 1.5
  > O.run_next length
  > O.stamp_next 7L
  > O.box_get erased "boxed"
  > O.wrap_length "four"
  > O.describe_all erased string_of_int [1; 2]
  > { O.describe = string_of_int }
  > O.callback_call { O.run = succ_io } token
  > O.mk_callback (fun n _ -> succ n)
  > O.callback_call made token
  > (O.describe_key : (Lean_types.Nat.t -> string) O.key)
  > O.apply_box succ (nat 5)
  > O.apply_box (O.box_get erased { O.item = { O.item = succ } }) (nat 5)
  > O.box_fin O.boxed_fin
  > O.level_up { O.n = 3 }
  > O.temp_colder { O.deg = Lean_types.Uint8.of_int 3 }
  > { O.reading with name = "other" }
  > O.signed 5L
  > O.render O.adapters
  > O.apply_wrap O.wrap_fn (nat 41)
  > (O.single : Lean_types.Nat.t)
  > O.single_text "text"
  > END
  O.office_name O.accounts: exit 2
  but an expression was expected of type
  O.department_name O.london: exit 2
  but an expression was expected of type
  (O.accounts : string O.key): exit 2
  but an expression was expected of type
  O.office_name Onefielduser.home_key: exit 2
  but an expression was expected of type
  (Onefielduser.key_of_box : string O.key): exit 2
  but an expression was expected of type
  O.department_shout "Sales": exit 2
  but an expression was expected of type
  O.department_shout ({ O.name = "Sales" } : O.office): exit 2
  but an expression was expected of type
  O.meters_double 1.5: exit 2
  but an expression was expected of type
  O.run_next length: exit 2
  but an expression was expected of type
  O.stamp_next 7L: exit 2
  but an expression was expected of type
  O.box_get erased "boxed": exit 2
  but an expression was expected of type
  O.wrap_length "four": exit 2
  but an expression was expected of type
  O.describe_all erased string_of_int [1; 2]: exit 2
  but an expression was expected of type
  { O.describe = string_of_int }: exit 2
  Cannot create values of the private type
  O.callback_call { O.run = succ_io } token: exit 2
  Cannot create values of the private type
  O.mk_callback (fun n _ -> succ n): exit 2
  This expression should not be a function
  O.callback_call made token: exit 2
  but an expression was expected of type
  (O.describe_key : (Lean_types.Nat.t -> string) O.key): exit 2
  but an expression was expected of type
  O.apply_box succ (nat 5): exit 2
  but an expression was expected of type
  O.apply_box (O.box_get erased { O.item = { O.item = succ } }) (nat 5): exit 2
  but an expression was expected of type
  O.box_fin O.boxed_fin: exit 2
  but an expression was expected of type
  O.level_up { O.n = 3 }: exit 2
  but an expression was expected of type
  O.temp_colder { O.deg = Lean_types.Uint8.of_int 3 }: exit 2
  but an expression was expected of type
  { O.reading with name = "other" }: exit 2
  Cannot create values of the private type
  O.signed 5L: exit 2
  but an expression was expected of type
  O.render O.adapters: exit 2
  but an expression was expected of type
  O.apply_wrap O.wrap_fn (nat 41): exit 2
  but an expression was expected of type
  (O.single : Lean_types.Nat.t): exit 2
  but an expression was expected of type
  O.single_text "text": exit 2
  but an expression was expected of type
  $ for use in describe_key boxed_fin fin_key; do
  >   grep -x "val $use : Lean_value.t" _lean/Onefield.mli
  > done
  val describe_key : Lean_value.t
  val boxed_fin : Lean_value.t
  val fin_key : Lean_value.t
  $ while IFS= read -r line; do
  >   grep -x -F -e "$line" _lean/Onefield.mli
  > done <<'END'
  > val adapters : (string -> string) list
  > val wrap_fn : Lean_types.Nat.t -> Lean_types.Nat.t
  > END
  val adapters : (string -> string) list
  val wrap_fn : Lean_types.Nat.t -> Lean_types.Nat.t

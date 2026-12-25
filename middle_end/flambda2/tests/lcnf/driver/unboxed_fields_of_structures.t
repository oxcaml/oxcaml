A field that Lean stores unboxed has the type of its storage, also where
its Lean type is a structure that Lean represents by a number. Such a
structure can have a proof about the number, or a private constructor.
OxCaml code could store a number that is not a value of the structure, so a
type that has such a field is private: OxCaml code reads its values and
matches on them, and only Lean code builds them. A type parameter that
occurs only in the Lean type of such a field is lost, so the type is then
abstract. A structure that OxCaml code may build from its field in any
case, such as a signed integer of 64 bits or a structure of a float without
a proof, does not make the type private: every number that OxCaml code can
store in the field is a value that it can build.

  $ cat > Unboxedfields.lean <<'END'
  > structure Amount where
  >   cents : UInt64
  >   positive : cents > 0
  > structure Payment where
  >   payee : String
  >   amount : Amount
  > def Payment.isPositive (p : Payment) : Bool := p.amount.cents > 0
  > def payment : Payment := ⟨"store", ⟨5, by decide⟩⟩
  > structure Idx where
  >   i : USize
  >   h : i.toNat < 4
  > def Idx.ofNat (n : Nat) : Idx :=
  >   if h : (USize.ofNat (n % 4)).toNat < 4 then ⟨USize.ofNat (n % 4), h⟩
  >   else ⟨0, by decide⟩
  > structure Slot where
  >   idx : Idx
  >   name : String
  > def table : Array String := #["a", "b", "c", "d"]
  > def Slot.get (s : Slot) : String :=
  >   s.name ++ "=" ++
  >     table[s.idx.i.toNat]'(by have := s.idx.h; simp [table]; omega)
  > def slot : Slot := ⟨Idx.ofNat 2, "two"⟩
  > structure Token where
  >   private mk ::
  >   id : UInt64
  > def Token.issue (n : Nat) : Token := ⟨2 * n.toUInt64⟩
  > structure Prob where
  >   private mk ::
  >   p : Float
  > def Prob.ofFloat (x : Float) : Prob :=
  >   ⟨if x < 0.0 then 0.0 else if x > 1.0 then 1.0 else x⟩
  > inductive Event where
  >   | none
  >   | signed (by_ : Token) (what : String)
  >   | likely (p : Prob) (what : String)
  > def Event.show : Event → String
  >   | .none => "none"
  >   | .signed t what => s!"{what}: signed by token {t.id}"
  >   | .likely p what => s!"{what}: probability {p.p}"
  > def event : Event := .signed (Token.issue 21) "deploy"
  > def likely : Event := .likely (Prob.ofFloat 0.25) "rain"
  > structure Stamp (α : Type) where
  >   private mk ::
  >   time : UInt64
  > structure Stamped (α : Type) where
  >   item : α
  >   stamp : Stamp α
  > def stamped : Stamped String := ⟨"item", ⟨3⟩⟩
  > def Stamped.time {α : Type} (s : Stamped α) : UInt64 := s.stamp.time
  > structure Meters where
  >   v : Float
  > structure Distance where
  >   meters : Meters
  > structure Entry where
  >   amount : Int64
  >   memo : String
  > structure Leg where
  >   dist : Distance
  >   name : String
  > def Entry.total (es : List Entry) : Int :=
  >   es.foldl (fun a e => a + e.amount.toInt) 0
  > def Leg.length (l : Leg) : Float := l.dist.meters.v
  > END
  $ cat > unboxedfields_values.ml <<'END'
  > module U = Unboxedfields
  > external box_int64 : int64_u -> int64 = "%box_int64"
  > external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"
  > external box_float : float# -> float = "%box_float"
  > END
  $ cat unboxedfields_values.ml - > unboxedfields_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   let p = U.payment in
  >   Printf.printf "%s %Ld %b\n" p.payee (box_int64 p.amount)
  >     (U.payment_is_positive p);
  >   Printf.printf "%s %nd\n" (U.slot_get U.slot) (box_nativeint U.slot.idx);
  >   (match U.event with
  >    | U.Signed (what, token) ->
  >      Printf.printf "%s %Ld\n" what (box_int64 token)
  >    | U.Likely _ | U.None -> ());
  >   (match U.likely with
  >    | U.Likely (what, p) -> Printf.printf "%s %g\n" what (box_float p)
  >    | U.Signed _ | U.None -> ());
  >   print_endline (U.event_show U.event);
  >   Printf.printf "%Ld\n" (U.stamped_time Lean_value.erased U.stamped);
  >   let entry amount memo : U.entry = { memo; amount } in
  >   print_endline
  >     (Lean_types.Int.to_string
  >        (U.entry_total [entry (-#5L) "a"; entry #7L "b"]));
  >   Printf.printf "%g\n" (U.leg_length { U.name = "leg"; dist = #2.5 })
  > END
  $ ocamlopt_lean -O3 -I _lean -c Unboxedfields.lean
  $ ocamlopt_lean -O3 -I _lean Unboxedfields.cmx unboxedfields_client.ml \
  >   -o unboxedfields.exe
  $ ./unboxedfields.exe
  store 5 true
  two=c 2
  deploy 42
  rain 0.25
  deploy: signed by token 42
  3
  2
  2.5
  $ while IFS= read -r use; do
  >   { cat unboxedfields_values.ml; echo "let _ = $use"; } \
  >     > unboxedfields_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c unboxedfields_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'Cannot create values of the private type' \
  >     -e 'Unbound record field' ill_typed.log
  > done <<'END'
  > { U.payee = "store"; amount = #0L }
  > { U.name = "forged"; idx = #100_000_000n }
  > { U.slot with name = "renamed" }
  > U.Signed ("deploy", #1L)
  > U.Likely ("rain", #7.0)
  > U.stamped.item
  > END
  { U.payee = "store"; amount = #0L }: exit 2
  Cannot create values of the private type
  { U.name = "forged"; idx = #100_000_000n }: exit 2
  Cannot create values of the private type
  { U.slot with name = "renamed" }: exit 2
  Cannot create values of the private type
  U.Signed ("deploy", #1L): exit 2
  Cannot create values of the private type
  U.Likely ("rain", #7.0): exit 2
  Cannot create values of the private type
  U.stamped.item: exit 2
  Unbound record field
  $ for use in amount idx token prob "'a stamp" "'a stamped"; do
  >   grep -q -x -E "(type|and) $use" _lean/Unboxedfields.mli &&
  >     echo "$use is abstract"
  > done
  amount is abstract
  idx is abstract
  token is abstract
  prob is abstract
  'a stamp is abstract
  'a stamped is abstract

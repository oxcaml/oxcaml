A function that takes the token of the state of IO is an action only where
it returns the result of an action for that state, as BaseIO Nat does. Lean
code treats any other function of the token as a pure function: it can use
a proof about the result of one call for the result of another. The
interface gave such a function the type of an action. OxCaml code then
supplied a counter for the field of Clock, and Lean code read outside an
array. The function is now a pure function: a structure with such a field
is private, and OxCaml code names the conversion to supply one, also to
pass back the one that Lean code supplied. The function other returns the
result of an action for another state, which is a Lean_value.t (see
results_of_actions.t), so OxCaml code converts that result as well. The
token of such a function has the type Lean_value.token, as that of an
action has. A function of the token that Lean code supplies therefore has
the type of an action, and OxCaml code can pass it where Lean code expects
an action, through Lean_value.action0 as for any action: twice runs zero
as an action that has no effect. In the other direction OxCaml code names
Lean_value.unchecked_pure, as for next 1, which is an action.

  $ cat > Rawclock.lean <<'END'
  > structure Clock where
  >   now : ST.Internal.Void IO.RealWorld → Nat
  > @[noinline] def pick (c : Clock) (w : ST.Internal.Void IO.RealWorld)
  >     (xs : Array String) (h : c.now w < xs.size) : String :=
  >   xs[c.now w]
  > def lookup (c : Clock) (xs : Array String) : BaseIO String := fun w =>
  >   if h : c.now w < xs.size then ⟨pick c w xs h, w⟩ else ⟨"none", w⟩
  > def lookupWith (now : ST.Internal.Void IO.RealWorld → Nat)
  >     (xs : Array String) : BaseIO String :=
  >   lookup ⟨now⟩ xs
  > def names : Array String := #["a", "b", "c", "d"]
  > def zero : Clock := ⟨fun _ => 0⟩
  > def other (w : ST.Internal.Void IO.RealWorld) : ST.Out Unit Nat :=
  >   ⟨zero.now w, ST.Internal.Void.mk ()⟩
  > def runOther (act : ST.Internal.Void IO.RealWorld → ST.Out Unit Nat) :
  >     BaseIO Nat := fun w => ⟨(act w).val, w⟩
  > def next (n : Nat) : BaseIO Nat := pure (n + 1)
  > @[noinline] def twice (act : BaseIO Nat) : BaseIO Nat := do
  >   return (← act) + (← act) + 5
  > END
  $ cat > rawclock_values.ml <<'END'
  > module R = Rawclock
  > let nat = Lean_types.Nat.of_int
  > let token = Lean_value.token
  > let calls = ref 0
  > let now (_ : Lean_value.token) =
  >   incr calls;
  >   nat (if !calls <= 1 then 0 else 1_000_000)
  > END
  $ cat rawclock_values.ml - > rawclock_client.ml <<'END'
  > let pure = Lean_value.unchecked_pure
  > let unchecked = Lean_value.unchecked
  > let show n = print_endline (Lean_types.Nat.to_string n)
  > let () =
  >   Lean_program.start ();
  >   print_endline (R.lookup (pure R.zero) R.names token);
  >   print_endline (R.lookup_with (pure (fun _ -> nat 2)) R.names token);
  >   show (R.zero token);
  >   show (R.run_other (pure (fun w -> unchecked (R.other w))) token);
  >   show (R.next (nat 1) token);
  >   show (R.twice (Lean_value.action0 R.zero) token)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Rawclock.lean
  $ ocamlopt_lean -O3 -I _lean Rawclock.cmx rawclock_client.ml -o rawclock.exe
  $ ./rawclock.exe
  a
  c
  0
  0
  2
  5
  $ while IFS= read -r use; do
  >   { cat rawclock_values.ml; echo "let _ = $use"; } \
  >     > rawclock_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c rawclock_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'Cannot create values of the private type' \
  >     -e 'but an expression was expected of type' ill_typed.log
  > done <<'END'
  > ignore ({ R.now } : R.clock)
  > R.lookup now R.names token
  > R.lookup R.zero R.names token
  > R.lookup_with now R.names token
  > R.run_other now token
  > R.lookup_with (R.next (nat 1)) R.names token
  > R.twice R.zero token
  > END
  ignore ({ R.now } : R.clock): exit 2
  Cannot create values of the private type
  R.lookup now R.names token: exit 2
  but an expression was expected of type
  R.lookup R.zero R.names token: exit 2
  but an expression was expected of type
  R.lookup_with now R.names token: exit 2
  but an expression was expected of type
  R.run_other now token: exit 2
  but an expression was expected of type
  R.lookup_with (R.next (nat 1)) R.names token: exit 2
  but an expression was expected of type
  R.twice R.zero token: exit 2
  but an expression was expected of type
  $ while IFS= read -r line; do
  >   grep -x -F -e "$line" _lean/Rawclock.mli
  > done <<'END'
  > type clock = private {
  >   now : Lean_value.token -> Lean_types.Nat.t;
  > val next : Lean_types.Nat.t -> Lean_value.token -> Lean_types.Nat.t
  > val zero : Lean_value.token -> Lean_types.Nat.t
  > END
  type clock = private {
    now : Lean_value.token -> Lean_types.Nat.t;
  val next : Lean_types.Nat.t -> Lean_value.token -> Lean_types.Nat.t
  val zero : Lean_value.token -> Lean_types.Nat.t

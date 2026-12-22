The result of an action has the type of its value only as the result of a
function that takes the token of the same state (see results_of_actions.t).
To compare the two states where they are not one expression, the exporter
reduced the state of the result first, also for a token that is not that
of IO. A state can reduce only by a long computation: State 12 reduces by
evaluating count 12 0, which exceeds the default limit on the depth of
recursion. A module with a function that takes the token of the state Unit
and returns the result of an action for the state State 12 was then not
exported. The exporter now reduces the state of the token first, which it
has reduced already to translate the token. It reduces the state of the
result only for the token of IO. The results of forward and of eforward
are each a Lean_value.t.

  $ cat > Longstate.lean <<'END'
  > set_option maxRecDepth 100000
  > def count : Nat → Nat → Nat
  >   | 0, acc => acc + 1
  >   | n + 1, acc => count n (count n acc)
  > def State (n : Nat) : Type := if count n 0 = 0 then Nat else Bool
  > def forward (value : ST.Out (State 12) Nat) (_ : ST.Internal.Void Unit) :
  >     ST.Out (State 12) Nat := value
  > def eforward (value : EST.Out String (State 12) Nat)
  >     (_ : ST.Internal.Void Unit) : EST.Out String (State 12) Nat := value
  > def main : IO Unit := do
  >   let v : State 12 := true
  >   let result := forward ⟨7, ST.Internal.Void.mk v⟩ (ST.Internal.Void.mk ())
  >   IO.println result.val
  >   match eforward (.ok 8 (ST.Internal.Void.mk v)) (ST.Internal.Void.mk ()) with
  >   | .ok n _ => IO.println n
  >   | .error e _ => IO.println e
  > END
  $ ocamlopt_lean -O3 -I _lean Longstate.lean -o longstate.exe
  $ ./longstate.exe
  7
  8
  $ grep -e '"forward"' -e '"eforward"' _lean/Longstate.lean-deps
  (value "eforward" () (arrow unchecked unchecked object))
  (value "forward" () (arrow unchecked unchecked object))

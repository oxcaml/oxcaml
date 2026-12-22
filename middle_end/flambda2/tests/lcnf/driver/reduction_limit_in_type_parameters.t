An error that Lean raises while the exporter examines the parameters of a
type names the module and the type. Lean raises such an error, which
carries no position, when a reduction exceeds one of its limits.

  $ cat > Reductionlimit.lean <<'END'
  > set_option maxRecDepth 100000
  > def count : Nat → Nat → Nat
  >   | 0, acc => acc + 1
  >   | n + 1, acc => count n (count n acc)
  > def Payload (n : Nat) : Type := if count n 0 = 0 then Nat else String
  > structure Message (key : Payload 12) where
  >   value : Nat
  >   label : String
  > END
  $ ocamlopt_lean -O3 -I _lean -c Reductionlimit.lean \
  >   > reductionlimit.log 2>&1
  [2]
  $ grep -o -F \
  >   'module Reductionlimit, declaration Message: maximum recursion' \
  >   reductionlimit.log
  module Reductionlimit, declaration Message: maximum recursion

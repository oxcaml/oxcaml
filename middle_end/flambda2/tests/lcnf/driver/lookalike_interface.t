An interface whose first line merely resembles that of a generated
interface is treated as hand-written, and rejected.

  $ echo 'def myValue : Bool := true' > Lookalike.lean
  $ printf '%s\n' \
  >   '(* The Lean module Lookalike is maintained by our project. *)' \
  >   'val my_value : bool' > Lookalike.mli
  $ cp Lookalike.mli lookalike.expected
  $ ocamlopt_lean -O3 -I _lean -c Lookalike.lean > compile.log 2>&1
  [2]
  $ grep -o -F 'Lookalike.mli for this Lean module' compile.log
  Lookalike.mli for this Lean module
  $ cmp Lookalike.mli lookalike.expected

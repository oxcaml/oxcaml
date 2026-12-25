A constructor with scalar fields and more than 254 other fields is
rejected, with a message that names the type. An OxCaml block cannot have
that many fields before its scalar fields. A constructor with 254 other
fields is compiled. The fields of a constructor that do not fit into one
object are in an object that Lean names after the constructor, with the
component spill. A constructor of that name is not taken for it.

  $ for n in 254 255; do
  >   {
  >     echo "structure Wide$n where"
  >     for i in $(seq 1 "$n"); do echo "  f$i : Nat"; done
  >     echo "  flag : Bool"
  >     echo "@[noinline] def wide$n (n : Nat) (b : Bool) : Wide$n :="
  >     printf '  { flag := b'
  >     for i in $(seq 1 "$n"); do printf ', f%d := n + %d' "$i" "$i"; done
  >     echo ' }'
  >     echo "def main : IO Unit := do"
  >     echo "  let w := wide$n 1 true"
  >     echo "  IO.println s!\"{w.f1} {w.f$n} {w.flag}\""
  >   } > "Wide$n.lean"
  > done
  $ ocamlopt_lean -O3 -I _lean Wide254.lean -o wide254.exe
  $ ./wide254.exe
  2 255 true
  $ ocamlopt_lean -O3 -I _lean -c Wide255.lean > compile.log 2>&1
  [2]
  $ grep -o \
  >   'type Wide255 has scalar fields and more than 254 object fields' \
  >   compile.log
  type Wide255 has scalar fields and more than 254 object fields
  $ {
  >   echo 'set_option maxRecDepth 4096'
  >   echo 'set_option maxHeartbeats 2000000'
  >   echo 'inductive Nest where'
  >   printf '  | mk ('
  >   for i in $(seq 1 256); do printf 'n%d ' "$i"; done
  >   echo ': Nat)'
  >   echo '  | mk.spill (n : Nat)'
  >   printf '@[noinline] def build (n : Nat) := Nest.mk'
  >   for i in $(seq 1 256); do printf ' n'; done
  >   echo
  >   echo '@[noinline] def readLast : Nest → Nat'
  >   printf '  | .mk'
  >   for i in $(seq 1 255); do printf ' _'; done
  >   echo ' n => n'
  >   echo '  | Nest.mk.spill n => n + 1'
  >   echo 'def main : IO Unit :='
  >   printf '  IO.println s!"{readLast (build 42)} '
  >   echo '{readLast (Nest.mk.spill 7)}"'
  > } > Spillname.lean
  $ ocamlopt_lean -O3 -I _lean Spillname.lean -o spillname.exe
  $ ./spillname.exe
  42 8

The interface generated for a module can name a type of a module that the
source does not import, since Lean infers the types of declarations. A
build system passes the directory of the unit of that module with -H. The
interface is compiled with that unit in scope, with and without -for-pack.

  $ cat > Hiddenpoint.lean <<END
  > structure Point where
  >   x : Nat
  >   y : Nat
  > END
  $ cat > Hiddenmiddle.lean <<END
  > import Hiddenpoint
  > def point : Point := ⟨12, 13⟩
  > def coord (p : Point) : Nat := p.y
  > END
  $ cat > Hiddenuser.lean <<END
  > import Hiddenmiddle
  > def data := point
  > def result : Nat := coord data
  > END
  $ echo 'let () = print_endline (Lean_types.Nat.to_string Hiddenuser.result)' \
  >   > hiddenclient.ml
  $ mkdir hiddentypes hiddenpacked
  $ ocamlopt_lean -O3 -I _lean -c -o hiddentypes/Hiddenpoint.cmx \
  >   Hiddenpoint.lean
  $ ocamlopt_lean -O3 -I _lean -I hiddentypes -c Hiddenmiddle.lean
  $ ocamlopt_lean -O3 -I _lean -H hiddentypes -c Hiddenuser.lean
  $ ocamlopt_lean -O3 -I _lean -H hiddentypes -c hiddenclient.ml
  $ ocamlopt_lean -O3 -I _lean hiddentypes/Hiddenpoint.cmx Hiddenmiddle.cmx \
  >   Hiddenuser.cmx hiddenclient.cmx -o hiddenclient.exe
  $ ./hiddenclient.exe
  13
  $ ocamlopt_lean -O3 -I _lean -for-pack Hiddenpack -c \
  >   -o hiddenpacked/Hiddenpoint.cmx Hiddenpoint.lean
  $ ocamlopt_lean -O3 -I _lean -for-pack Hiddenpack -I hiddenpacked -c \
  >   Hiddenmiddle.lean
  $ ocamlopt_lean -O3 -I _lean -for-pack Hiddenpack -H hiddenpacked -c \
  >   Hiddenuser.lean

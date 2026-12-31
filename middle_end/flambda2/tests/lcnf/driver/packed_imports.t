Two Lean modules compiled for the same pack can refer to each other, as
OxCaml units can. The second module must be linked with the first, which
has an initialiser. The modules are first compiled without -for-pack, so
that the units of Lean's libraries that they need are not compiled for
the pack. The first module can also be in a directory of -H.

  $ cat > Packedbase.lean <<END
  > initialize bias : Nat ← pure 7
  > @[noinline] def helper (n : Nat) : Nat := n * 2 + 1
  > def constant : Nat := 12345678901234567890
  > END
  $ cat > Packeduser.lean <<END
  > import Packedbase
  > def total (n : Nat) : Nat := helper n + constant + bias
  > END
  $ cat > packedclient.ml <<END
  > let () =
  >   print_endline
  >     Lean_types.Nat.(to_string (Packed.Packeduser.total (of_int 20)))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Packedbase.lean Packeduser.lean
  $ ocamlopt_lean -O3 -I _lean -for-pack Packed -c Packedbase.lean
  $ ocamlopt_lean -O3 -I _lean -for-pack Packed -c Packeduser.lean
  $ ocamlopt_lean -O3 -I _lean -pack Packedbase.cmx Packeduser.cmx \
  >   -o Packed.cmx
  $ ocamlopt_lean -O3 -I _lean unix.cmxa lean_runtime.cmxa \
  >   _lean/lean_lib.cmxa Packed.cmx packedclient.ml -o packedclient.exe
  $ ./packedclient.exe
  12345678901234567938
  $ mkdir packedhidden
  $ rm Packedbase.cmi Packedbase.cmx Packedbase.o
  $ ocamlopt_lean -O3 -I _lean -for-pack Packed -c \
  >   -o packedhidden/Packedbase.cmx Packedbase.lean
  $ ocamlopt_lean -O3 -I _lean -for-pack Packed -H packedhidden \
  >   -c Packeduser.lean

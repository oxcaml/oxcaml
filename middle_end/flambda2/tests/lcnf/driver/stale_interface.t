A client compiled against the interface of a Lean module cannot be linked
with the module once the module has changed, even under -opaque.

  $ echo 'def word : String := "hello"' > Swap.lean
  $ ocamlopt_lean -O3 -I _lean -c -opaque Swap.lean
  $ cat > swap_client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline Swap.word
  > END
  $ ocamlopt_lean -O3 -I _lean -c swap_client.ml
  $ echo 'def word : Bool := true' > Swap.lean
  $ ocamlopt_lean -O3 -I _lean -c -opaque Swap.lean
  $ ocamlopt_lean -O3 -I _lean Swap.cmx swap_client.cmx -o swap.exe \
  >   > link.log 2>&1
  [2]
  $ grep -o 'inconsistent assumptions over interface Swap' link.log
  inconsistent assumptions over interface Swap

The interface of a Lean module contains no value for a declaration marked
unsafe, since its type does not describe what it can do: unsafeCast would
cast anything to anything. A safe declaration implemented by an unsafe one
does appear, with the type of the safe declaration.

  $ cat > Unsafedecls.lean <<END
  > unsafe def forge (n : Nat) : NonScalar := unsafeCast n
  > unsafe def countImpl (s : String) : Nat := s.length
  > @[implemented_by countImpl] def count (s : String) : Nat := s.length
  > def word : String := "safe"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Unsafedecls.lean
  $ cat > unsafedecls_client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline Unsafedecls.word;
  >   print_endline (Lean_types.Nat.to_string (Unsafedecls.count "four"))
  > END
  $ ocamlopt_lean -O3 -I _lean Unsafedecls.cmx unsafedecls_client.ml \
  >   -o unsafedecls.exe
  $ ./unsafedecls.exe
  safe
  4
  $ while IFS= read -r use; do
  >   echo "let _ = $use" > unsafedecls_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c unsafedecls_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "exit $?"
  >   grep -o 'Unbound value' ill_typed.log
  > done <<END
  > Unsafedecls.forge
  > Unsafedecls.count_impl
  > Init__Prelude.unsafe_cast
  > END
  exit 2
  Unbound value
  exit 2
  Unbound value
  exit 2
  Unbound value

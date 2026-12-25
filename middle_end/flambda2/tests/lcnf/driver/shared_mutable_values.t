ShareCommon.shareCommon returns its argument. It used to merge the equal
parts of a value, which it visited as if Lean code had created all of it.
An OxCaml client can apply a Lean function at an OxCaml type that has
mutable values, and two equal references, byte sequences or arrays then
became one object: a write to one changed the other. The function reaches
such a value through a type variable (share), through a function in a field
of a value whose type has no variable (poly), and through a structure that
contains a type (Boxed).

  $ cat > Sharedvalues.lean <<'END'
  > structure Poly where
  >   f : {α : Type} → α → α
  > def poly : Poly := ⟨ShareCommon.shareCommon⟩
  > def Poly.apply {α : Type} (p : Poly) (x : α) : α := p.f x
  > structure Boxed where
  >   T : Type
  >   val : T
  >   run : T → String
  > def box {α : Type} (x : α) (f : α → String) : Boxed := ⟨α, x, f⟩
  > def Boxed.share (b : Boxed) : Boxed := ShareCommon.shareCommon b
  > def Boxed.show (b : Boxed) : String := b.run b.val
  > def share {α : Type} (x : α) : α := ShareCommon.shareCommon x
  > END
  $ cat > sharedvalues_client.ml <<'END'
  > module S = Sharedvalues
  > let erased = Lean_value.erased
  > let show (_, b) = Printf.sprintf "the second is %b" !b
  > let second (a, b) =
  >   a := 5;
  >   show (a, b)
  > let () =
  >   Lean_program.start ();
  >   print_endline (second (S.share erased (ref 0, ref false)));
  >   print_endline (second (S.poly_apply erased S.poly (ref 0, ref false)));
  >   let a = ref 0 in
  >   let show = Lean_value.unchecked_pure show in
  >   let boxed = S.box erased (a, ref false) show in
  >   let boxed = S.boxed_share boxed in
  >   a := 5;
  >   print_endline (S.boxed_show boxed);
  >   let bytes () = Bytes.of_string "aaaa" in
  >   let a, b = S.share erased (bytes (), bytes ()) in
  >   Bytes.set a 0 'z';
  >   Printf.printf "%s %s\n" (Bytes.to_string a) (Bytes.to_string b);
  >   let a, b = S.share erased ([| 1; 2 |], [| 1; 2 |]) in
  >   a.(0) <- 9;
  >   Printf.printf "%d %d\n" a.(0) b.(0)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Sharedvalues.lean
  $ ocamlopt_lean -O3 -I _lean Sharedvalues.cmx sharedvalues_client.ml \
  >   -o sharedvalues.exe
  $ ./sharedvalues.exe
  the second is false
  the second is false
  the second is false
  zaaa aaaa
  9 1

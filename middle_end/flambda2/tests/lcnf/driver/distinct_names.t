Lean declarations that would have the same OxCaml name are given different
names. The declaration that is spelt as the OxCaml name keeps it, and each
of the others is named after its own Lean name. A name therefore does not
depend on the order of the declarations. When a new declaration wants a
name that a client uses, the name is no longer bound, unless the new
declaration is spelt as that name. Constructors of different types can have
the same name, as in OxCaml.

  $ cat > Clashes.lean <<'END'
  > def foo_bar : String := "foo_bar"
  > 
  > def fooBar : String := "fooBar"
  > 
  > def Foo.bar : String := "Foo.bar"
  > 
  > def loneName : String := "loneName"
  > 
  > inductive Shape where
  >   | round
  >   | square (side : Nat)
  > 
  > inductive Hole where
  >   | round
  >   | deep (depth : Nat)
  > 
  > def Shape.describe : Shape → String
  >   | .round => "round shape"
  >   | .square _ => "square"
  > 
  > def Hole.describe : Hole → String
  >   | .round => "round hole"
  >   | .deep _ => "deep hole"
  > END
  $ cat > clashes_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   List.iter print_endline
  >     [ Clashes.foo_bar;
  >       Clashes.foo_bar_Lean_fooBar;
  >       Clashes.foo_bar_Lean_Foo_bar;
  >       Clashes.lone_name;
  >       Clashes.shape_describe Clashes.Round;
  >       Clashes.hole_describe Clashes.Round ]
  > END
  $ ocamlopt_lean -O3 -I _lean -c Clashes.lean
  $ ocamlopt_lean -O3 -I _lean Clashes.cmx clashes_client.ml -o clashes.exe
  $ ./clashes.exe
  foo_bar
  fooBar
  Foo.bar
  loneName
  round shape
  round hole
  $ echo 'def LoneName : String := "LoneName"' >> Clashes.lean
  $ ocamlopt_lean -O3 -I _lean -c Clashes.lean
  $ ocamlopt_lean -O3 -I _lean -c clashes_client.ml > client.log 2>&1
  [2]
  $ grep -o 'Unbound value Clashes.lone_name' client.log
  Unbound value Clashes.lone_name

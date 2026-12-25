A Lean type with computed fields is abstract in the interface. Lean stores
the computed values in the blocks of the type as extra fields, which its
constructors do not have. OxCaml code that matched on a value would
therefore read the wrong field, and code that constructed a value would
allocate a block that is too small. Values of the type can still be passed
around, including in fields of other types. Lean.Name is such a type.

  $ cat > Computedtype.lean <<END
  > inductive Node where
  >   | leaf
  >   | mark (s : String)
  > with
  >   @[computed_field] desc : Node → String
  >     | .leaf => "leaf"
  >     | .mark _ => "cached"
  > structure Holder where
  >   node : Node
  >   count : Nat
  > @[noinline] def make (s : String) : Node := .mark s
  > def holder (s : String) : Holder := { node := make s, count := 1 }
  > def text : Node → String
  >   | .leaf => "leaf"
  >   | .mark s => s
  > END
  $ ocamlopt_lean -O3 -I _lean -c Computedtype.lean
  $ cat > computedtype_client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   let h = Computedtype.holder "x" in
  >   print_endline (Computedtype.text h.Computedtype.node);
  >   print_endline (Computedtype.node_desc (Computedtype.make "y"))
  > END
  $ ocamlopt_lean -O3 -I _lean Computedtype.cmx computedtype_client.ml \
  >   -o computedtype.exe
  $ ./computedtype.exe
  x
  cached
  $ while IFS= read -r use; do
  >   echo "let _ = $use" > computedtype_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c computedtype_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "exit $?"
  >   grep -o 'Unbound constructor' ill_typed.log
  > done <<END
  > match Computedtype.make "x" with Computedtype.Mark s -> s | _ -> ""
  > Computedtype.text (Computedtype.Mark "x")
  > (Init__Prelude.Anonymous : Init__Prelude.lean_name)
  > END
  exit 2
  Unbound constructor
  exit 2
  Unbound constructor
  exit 2
  Unbound constructor

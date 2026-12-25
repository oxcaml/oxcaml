The exporter decides conservatively whether the representation of a type
depends on a parameter that is a value. A type is not declared where the
parameter occurs in a part of the type of a field that OxCaml cannot
express, also where that part is erased at run time or does not determine
what is stored. This is the case for a record with a field that is a
predicate on a type selected by the parameter, and for an extensional map,
whose field is a quotient by a relation that names the instances. It is
also the case where the instances are arguments of a declared type inside
an application of a family of types. The values of these types are
Lean_value.t, which OxCaml code passes back to Lean functions.

  $ cat > Erasedparams.lean <<'END'
  > import Std.Data.HashMap
  > import Std.Data.ExtHashMap
  > 
  > structure Schema (b : Bool) where
  >   pred : (if b then Nat else String) → Prop
  >   idx : Nat
  >   name : String
  > 
  > def schema : Schema true := ⟨fun _ => True, 7, "key"⟩
  > 
  > def Schema.label (s : Schema true) : String := s.name
  > 
  > def counts : Std.ExtHashMap String Nat :=
  >   (∅ : Std.ExtHashMap String Nat).insert "a" 5
  > 
  > def names : Std.ExtHashMap String String :=
  >   (∅ : Std.ExtHashMap String String).insert "a" "b"
  > 
  > def describe (m : Std.ExtHashMap String String) (k : String) : String :=
  >   "value: " ++ (m.get? k).getD "none"
  > 
  > structure Cache (α : Type) [BEq α] [Hashable α] (m : Type → Type) where
  >   table : m (Std.HashMap α Nat)
  >   hits : Nat
  > 
  > def cache : Cache String Option := ⟨none, 3⟩
  > 
  > structure Held (b : Bool) (m : Type → Type) where
  >   item : m (if b then Nat else String)
  >   count : Nat
  > 
  > def held : Held true Option := ⟨some (1 : Nat), 1⟩
  > END
  $ cat > erasedparams_client.ml <<'END'
  > module E = Erasedparams
  > 
  > let () =
  >   Lean_program.start ();
  >   print_endline (E.schema_label (Lean_value.unchecked E.schema));
  >   print_endline (E.describe (Lean_value.unchecked E.names) "a")
  > END
  $ ocamlopt_lean -O3 -I _lean -c Erasedparams.lean
  $ ocamlopt_lean -O3 -I _lean Erasedparams.cmx erasedparams_client.ml \
  >   -o erasedparams.exe
  $ ./erasedparams.exe
  key
  value: b
  $ for use in schema cache held; do
  >   grep -E "^(type|and) ([^=]* )?$use( |\$)" _lean/Erasedparams.mli
  > done
  [1]
  $ for use in schema counts names cache held; do
  >   grep -x "val $use : Lean_value.t" _lean/Erasedparams.mli
  > done
  val schema : Lean_value.t
  val counts : Lean_value.t
  val names : Lean_value.t
  val cache : Lean_value.t
  val held : Lean_value.t

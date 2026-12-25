A Lean type whose OxCaml name would be the name of the type of an unboxed
field does not replace that type in the interface. Otherwise the interface
would state that the field contains a value of the Lean type, which is a
pointer, instead of the scalar stored there.

  $ cat > Scalarnames.lean <<END
  > inductive Int64U where
  >   | boxed (name : String)
  >   | absent
  > inductive NativeintU where
  >   | sized (name : String)
  >   | unsized
  > inductive Float32U where
  >   | single (name : String)
  >   | double
  > structure Scalars where
  >   name : String
  >   wide : UInt64
  >   size : USize
  >   single : Float32
  > def scalars : Scalars :=
  >   { name := "scalars", wide := 5000000000, size := 6, single := 7.5 }
  > def describe (a : Int64U) (b : NativeintU) (c : Float32U) : String :=
  >   let a := match a with | .boxed name => name | .absent => "absent"
  >   let b := match b with | .sized name => name | .unsized => "unsized"
  >   let c := match c with | .single name => name | .double => "double"
  >   s!"{a} {b} {c}"
  > END
  $ cat > scalarnames_client.ml <<END
  > external box_int64 : int64_u -> int64 = "%box_int64"
  > external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"
  > external box_float32 : float32_u -> float32 = "%box_float32"
  > external float_of_float32 : float32 -> float = "%floatoffloat32"
  > let () =
  >   Lean_program.start ();
  >   let s = Scalarnames.scalars in
  >   Printf.printf "%s %Ld %nd %g %s\\n" s.Scalarnames.name
  >     (box_int64 s.Scalarnames.wide)
  >     (box_nativeint s.Scalarnames.size)
  >     (float_of_float32 (box_float32 s.Scalarnames.single))
  >     (Scalarnames.describe (Scalarnames.Boxed "a") Scalarnames.Unsized
  >        Scalarnames.Double)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Scalarnames.lean
  $ ocamlopt_lean -O3 -I _lean Scalarnames.cmx scalarnames_client.ml \
  >   -o scalarnames.exe
  $ ./scalarnames.exe
  scalars 5000000000 6 7.5 a unsized double

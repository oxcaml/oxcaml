A field that Lean stores unboxed in at most 32 bits has the type int#,
which has more values than the field can contain. A type that has such a
field is private: OxCaml code reads its values and matches on them, and
only Lean code builds them. A type whose unboxed fields have the range of
their OxCaml types is not private.

  $ cat > Smallfields.lean <<'END'
  > inductive Color where
  >   | red
  >   | green
  >   | blue
  > 
  > def Color.name : Color → String
  >   | .red => "red"
  >   | .green => "green"
  >   | .blue => "blue"
  > 
  > structure Pixel where
  >   color : Color
  >   on : Bool
  >   level : UInt8
  >   name : String
  > 
  > def Pixel.describe (p : Pixel) : String :=
  >   s!"{p.name} {p.color.name} {if p.on then "on" else "off"} {p.level}"
  > 
  > def pixel : Pixel := ⟨.green, true, 7, "px"⟩
  > 
  > def mkPixel (color : Color) (on : Bool) (name : String) : Pixel :=
  >   ⟨color, on, 0, name⟩
  > 
  > inductive Shape where
  >   | dot
  >   | tagged (color : Color) (name : String)
  > 
  > def shape : Shape := .tagged .blue "shape"
  > 
  > structure Wide where
  >   size : UInt64
  >   ratio : Float
  >   name : String
  > 
  > def Wide.label (w : Wide) : String := s!"{w.name} {w.size} {w.ratio}"
  > END
  $ cat > smallfields_values.ml <<'END'
  > module S = Smallfields
  > 
  > external tag : int# -> int = "%tag_int"
  > 
  > external untag : int -> int# = "%untag_int"
  > END
  $ cat smallfields_values.ml - > smallfields_client.ml <<'END'
  > 
  > let () =
  >   Lean_program.start ();
  >   let p = S.pixel in
  >   Printf.printf "%s %d %d %d\n" p.name (tag p.color) (tag p.on)
  >     (tag p.level);
  >   print_endline (S.pixel_describe (S.mk_pixel S.Red false "made"));
  >   (match S.shape with
  >    | S.Tagged (name, color) -> Printf.printf "%s %d\n" name (tag color)
  >    | S.Dot -> ());
  >   print_endline (S.wide_label { S.size = #5L; ratio = #1.5; name = "wide" })
  > END
  $ ocamlopt_lean -O3 -I _lean -c Smallfields.lean
  $ ocamlopt_lean -O3 -I _lean Smallfields.cmx smallfields_client.ml \
  >   -o smallfields.exe
  $ ./smallfields.exe
  px 1 1 7
  made red off 0
  shape 2
  wide 5 1.500000
  $ while IFS= read -r use; do
  >   { cat smallfields_values.ml; echo "let _ = $use"; } \
  >     > smallfields_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c smallfields_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o 'Cannot create values of the private type' ill_typed.log
  > done <<'END'
  > { S.pixel with color = untag 1000 }
  > { S.pixel with on = untag 7 }
  > S.Tagged ("shape", untag 1000)
  > END
  { S.pixel with color = untag 1000 }: exit 2
  Cannot create values of the private type
  { S.pixel with on = untag 7 }: exit 2
  Cannot create values of the private type
  S.Tagged ("shape", untag 1000): exit 2
  Cannot create values of the private type

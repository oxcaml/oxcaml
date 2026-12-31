An integer of at most 32 bits has an abstract type of Lean_types, whose
conversion from int rejects a number outside the range of the Lean type.
Compiled Lean code relies on that range: it reads an array of 256 elements
at a UInt8 without a check. An OxCaml int is therefore not accepted where
Lean code expects such an integer, and an integer of one of these types is
not accepted for another. A signed integer is stored as the unsigned
integer with the same bits. Its conversions take and return the signed
number, as an argument, as a result and in a function that Lean code calls.
A field contains the stored number. The unsigned integers of 64 bits and
the characters have OxCaml types with the same values. A signed integer of
64 bits is a structure with one field, as it is in Lean (see
check_structures_with_one_field). The interfaces of Lean's library do not
declare these integers, which would be a second type for them.

  $ cat > Smallints.lean <<'END'
  > structure Tab where
  >   cells : Array Nat
  >   full : cells.size = 256
  > def tab : Tab := ⟨Array.range 256, by simp⟩
  > def Tab.get (t : Tab) (x : UInt8) : Nat :=
  >   t.cells[x.toNat]'(by have := x.toNat_lt; have := t.full; omega)
  > def u8ToNat (x : UInt8) : Nat := x.toNat
  > def u16ToNat (x : UInt16) : Nat := x.toNat
  > def u32ToNat (x : UInt32) : Nat := x.toNat
  > def u8Succ (x : UInt8) : UInt8 := x + 1
  > def i8ToInt (x : Int8) : Int := x.toInt
  > def i16ToInt (x : Int16) : Int := x.toInt
  > def i32ToInt (x : Int32) : Int := x.toInt
  > def i8Neg (x : Int8) : Int8 := -x
  > def i8 : Int8 := -1
  > def i16 : Int16 := -300
  > def i32 : Int32 := -70000
  > def i8Apply (f : Int8 → Int8) : String := toString (f (-3))
  > structure Signed where
  >   a : Int8
  >   b : Int16
  >   c : Int32
  >   name : String
  > def minus : Signed := ⟨-1, -1, -1, "minus"⟩
  > def mkSigned (a : Int8) (b : Int16) (c : Int32) : Signed :=
  >   ⟨a, b, c, "made"⟩
  > def Signed.show (s : Signed) : String := s!"{s.name} {s.a} {s.b} {s.c}"
  > def Signed.first (s : Signed) : Int8 := s.a
  > def Signed.second (s : Signed) : Int16 := s.b
  > def Signed.third (s : Signed) : Int32 := s.c
  > def wide : Array UInt32 := #[70000]
  > def sumBytes (a : Array UInt8) : Nat := a.foldl (fun n b => n + b.toNat) 0
  > def u64ToNat (x : UInt64) : Nat := x.toNat
  > def i64ToInt (x : Int64) : Int := x.toInt
  > def usizeToNat (x : USize) : Nat := x.toNat
  > def code (c : Char) : Nat := c.toNat
  > END
  $ cat > smallints_values.ml <<'END'
  > module S = Smallints
  > module L = Lean_types
  > let show = L.Nat.to_string
  > let int = L.Int.to_string
  > external tag : int# -> int = "%tag_int"
  > END
  $ cat smallints_values.ml - > smallints_client.ml <<'END'
  > let () =
  >   Lean_program.start ();
  >   print_endline (show (S.tab_get S.tab (L.Uint8.of_int 255)));
  >   print_endline (show (S.u8_to_nat (L.Uint8.of_int 0)));
  >   print_endline (show (S.u16_to_nat (L.Uint16.of_int 65535)));
  >   print_endline (show (S.u32_to_nat (L.Uint32.of_int 4294967295)));
  >   Printf.printf "%d\n" (L.Uint8.to_int (S.u8_succ (L.Uint8.of_int 255)));
  >   print_endline (int (S.i8_to_int (L.Int8.of_int (-128))));
  >   print_endline (int (S.i16_to_int (L.Int16.of_int (-32768))));
  >   print_endline (int (S.i32_to_int (L.Int32.of_int 2147483647)));
  >   print_endline (int (S.i8_to_int (L.Int8.of_int (-1))));
  >   print_endline (int (S.i16_to_int (L.Int16.of_int 32767)));
  >   print_endline (int (S.i32_to_int (L.Int32.of_int (-2147483648))));
  >   Printf.printf "%d\n" (L.Int8.to_int (S.i8_neg (L.Int8.of_int 127)));
  >   Printf.printf "%d %d %d\n" (L.Int8.to_int S.i8) (L.Int16.to_int S.i16)
  >     (L.Int32.to_int S.i32);
  >   print_endline
  >     (S.i8_apply
  >        (Lean_value.unchecked_pure (fun x ->
  >             L.Int8.of_int (if L.Int8.to_int x = -3 then -128 else 1))));
  >   print_endline (S.signed_show S.minus);
  >   print_endline
  >     (S.signed_show
  >        (S.mk_signed (L.Int8.of_int (-128)) (L.Int16.of_int (-32768))
  >           (L.Int32.of_int (-2147483648))));
  >   print_endline
  >     (S.signed_show
  >        (S.mk_signed (L.Int8.of_int 127) (L.Int16.of_int 32767)
  >           (L.Int32.of_int 2147483647)));
  >   Printf.printf "%d %d %d\n"
  >     (L.Int8.to_int (S.signed_first S.minus))
  >     (L.Int16.to_int (S.signed_second S.minus))
  >     (L.Int32.to_int (S.signed_third S.minus));
  >   Printf.printf "%d %d %d\n" (tag S.minus.a) (tag S.minus.b)
  >     (tag S.minus.c);
  >   print_endline
  >     (show
  >        (S.sum_bytes
  >           (L.Array.of_list (List.map L.Uint8.of_int [200; 100]))));
  >   print_endline (show (S.u64_to_nat (-1L)));
  >   print_endline
  >     (int (S.i64_to_int { Init__Data__SInt__Basic.to_uint64 = -1L }));
  >   print_endline (show (S.usize_to_nat (-1n)));
  >   print_endline (show (S.code (Uchar.of_int 0x10FFFF)));
  >   List.iter
  >     (fun convert ->
  >       match convert () with
  >       | exception Invalid_argument message -> print_endline message
  >       | () -> print_endline "accepted")
  >     [ (fun () -> ignore (L.Uint8.of_int 256));
  >       (fun () -> ignore (L.Uint8.of_int (-1)));
  >       (fun () -> ignore (L.Uint16.of_int 65536));
  >       (fun () -> ignore (L.Uint32.of_int 4294967296));
  >       (fun () -> ignore (L.Uint32.of_int (-1)));
  >       (fun () -> ignore (L.Int8.of_int 128));
  >       (fun () -> ignore (L.Int8.of_int (-129)));
  >       (fun () -> ignore (L.Int16.of_int 32768));
  >       (fun () -> ignore (L.Int32.of_int (-2147483649))) ]
  > END
  $ ocamlopt_lean -O3 -I _lean -c Smallints.lean
  $ ocamlopt_lean -O3 -I _lean Smallints.cmx smallints_client.ml \
  >   -o smallints.exe
  $ ./smallints.exe
  255
  0
  65535
  4294967295
  0
  -128
  -32768
  2147483647
  -1
  32767
  -2147483648
  -127
  -1 -300 -70000
  -128
  minus -1 -1 -1
  made -128 -32768 -2147483648
  made 127 32767 2147483647
  -1 -1 -1
  255 65535 4294967295
  300
  18446744073709551615
  -1
  18446744073709551615
  1114111
  Lean_types.Uint8.of_int: expected an integer in 0..255, got 256
  Lean_types.Uint8.of_int: expected an integer in 0..255, got -1
  Lean_types.Uint16.of_int: expected an integer in 0..65535, got 65536
  Lean_types.Uint32.of_int: expected an integer in 0..4294967295, got 4294967296
  Lean_types.Uint32.of_int: expected an integer in 0..4294967295, got -1
  Lean_types.Int8.of_int: expected an integer in -128..127, got 128
  Lean_types.Int8.of_int: expected an integer in -128..127, got -129
  Lean_types.Int16.of_int: expected an integer in -32768..32767, got 32768
  Lean_types.Int32.of_int: expected an integer in -2147483648..2147483647, got -2147483649
  $ while IFS= read -r use; do
  >   { cat smallints_values.ml; echo "let _ = $use"; } \
  >     > smallints_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c smallints_ill_typed.ml \
  >     > ill_typed.log 2>&1
  >   echo "$use: exit $?"
  >   grep -o -e 'but an expression was expected of type' ill_typed.log
  > done <<'END'
  > S.tab_get S.tab (-1)
  > S.u8_to_nat 256
  > S.u8_to_nat (L.Uint16.of_int 3)
  > S.u32_to_nat (L.Uint8.of_int 3)
  > S.i8_to_int (L.Uint8.of_int 3)
  > S.i8_to_int (-1)
  > S.sum_bytes S.wide
  > S.sum_bytes (L.Array.of_list [1; 2])
  > (S.u8_succ (L.Uint8.of_int 1) : int)
  > (S.i8 : int)
  > S.i8_apply (Lean_value.unchecked_pure (fun x -> x + 1))
  > S.mk_signed (-1) (-1) (-1)
  > END
  S.tab_get S.tab (-1): exit 2
  but an expression was expected of type
  S.u8_to_nat 256: exit 2
  but an expression was expected of type
  S.u8_to_nat (L.Uint16.of_int 3): exit 2
  but an expression was expected of type
  S.u32_to_nat (L.Uint8.of_int 3): exit 2
  but an expression was expected of type
  S.i8_to_int (L.Uint8.of_int 3): exit 2
  but an expression was expected of type
  S.i8_to_int (-1): exit 2
  but an expression was expected of type
  S.sum_bytes S.wide: exit 2
  but an expression was expected of type
  S.sum_bytes (L.Array.of_list [1; 2]): exit 2
  but an expression was expected of type
  (S.u8_succ (L.Uint8.of_int 1) : int): exit 2
  but an expression was expected of type
  (S.i8 : int): exit 2
  but an expression was expected of type
  S.i8_apply (Lean_value.unchecked_pure (fun x -> x + 1)): exit 2
  but an expression was expected of type
  S.mk_signed (-1) (-1) (-1): exit 2
  but an expression was expected of type
  $ grep -E "^(type|and) u?int(8|16|32)_?( |\$)" _lean/Init__Prelude.mli \
  >   _lean/Init__Data__SInt__Basic.mli
  [1]

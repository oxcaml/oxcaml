(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-jkind-bounds/poly_variant_row_limit.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* CR layouts v2.8: This isn't currently accepted because we have a restriction
   that we don't do inference when the polymorphic variant has more than 100
   rows. In the future, we should remove this restriction. Internal ticket
   5435. *)
module N : sig end = struct
  type r101 =
      [ `A0 of int | `A1 of int | `A2 of int | `A3 of int | `A4 of int
        | `A5 of int | `A6 of int | `A7 of int | `A8 of int | `A9 of int
        | `A10 of int | `A11 of int | `A12 of int | `A13 of int | `A14 of int
        | `A15 of int | `A16 of int | `A17 of int | `A18 of int | `A19 of int
        | `A20 of int | `A21 of int | `A22 of int | `A23 of int | `A24 of int
        | `A25 of int | `A26 of int | `A27 of int | `A28 of int | `A29 of int
        | `A30 of int | `A31 of int | `A32 of int | `A33 of int | `A34 of int
        | `A35 of int | `A36 of int | `A37 of int | `A38 of int | `A39 of int
        | `A40 of int | `A41 of int | `A42 of int | `A43 of int | `A44 of int
        | `A45 of int | `A46 of int | `A47 of int | `A48 of int | `A49 of int
        | `A50 of int | `A51 of int | `A52 of int | `A53 of int | `A54 of int
        | `A55 of int | `A56 of int | `A57 of int | `A58 of int | `A59 of int
        | `A60 of int | `A61 of int | `A62 of int | `A63 of int | `A64 of int
        | `A65 of int | `A66 of int | `A67 of int | `A68 of int | `A69 of int
        | `A70 of int | `A71 of int | `A72 of int | `A73 of int | `A74 of int
        | `A75 of int | `A76 of int | `A77 of int | `A78 of int | `A79 of int
        | `A80 of int | `A81 of int | `A82 of int | `A83 of int | `A84 of int
        | `A85 of int | `A86 of int | `A87 of int | `A88 of int | `A89 of int
        | `A90 of int | `A91 of int | `A92 of int | `A93 of int | `A94 of int
        | `A95 of int | `A96 of int | `A97 of int | `A98 of int | `A99 of int
        | `A100 of int ]
  type t101 : immutable_data = r101
end
[%%expect.error {|
File "_", line 23, characters 2-35:
Error: The layout of type r101 is value
         because it's a polymorphic variant type that has more than 100 entries.
       But the layout of type r101 must be a sublayout of value non_float
         because of the definition of t101 at file "<phrase_0>", line 23, characters 2-35.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

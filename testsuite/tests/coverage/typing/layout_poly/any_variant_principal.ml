(* TEST
 flags = "-extension layout_poly_alpha";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/layout_poly/any_variant.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Reading through a block index. *)

external get_int_idx : 'a -> ('a, int) idx_imm -> int = "%get_idx_imm"
[%%expect.type {|
external get_int_idx : 'a -> ('a, int) idx_imm -> int = "%get_idx_imm"
|}]

type ('a : any) pair = #('a * 'a)
[%%expect.type {|
type ('a : any) pair = #('a * 'a)
|}]
type ('a : any) fields_256 = 'a pair pair pair pair pair pair pair pair
[%%expect.type {|
type ('a : any) fields_256 = 'a pair pair pair pair pair pair pair pair
|}]
type ('a : any) large_record = { fields : 'a fields_256; flat : float# }
[%%expect.type {|
type ('a : any) large_record = { fields : 'a fields_256; flat : float#; }
|}]

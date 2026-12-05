(* TEST
   flags += " -w -53";
   oxpect;
*)

(* From testsuite/tests/atomic-locs/atomic_fields.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Test polymorphic atomic fields *)
type poly_record = { mutable poly_field : 'a. 'a option [@atomic] }
[%%expect.type {|
type poly_record = { mutable poly_field : 'a. 'a option [@atomic]; }
|}]

(* Reading the field instantiates it, which is fine. *)
let test_poly_read (r : poly_record) = (r.poly_field : int option)
[%%expect.type {|
val test_poly_read : poly_record -> int option
|}]

let test_poly_atomic_loc (r : poly_record) = [%atomic.loc r.poly_field]
[%%expect.error {|
File "_", line 1, characters 45-71:
Error: Use of [%atomic.loc] with polymorphic record fields
       (here poly_field) is forbidden.
|}]

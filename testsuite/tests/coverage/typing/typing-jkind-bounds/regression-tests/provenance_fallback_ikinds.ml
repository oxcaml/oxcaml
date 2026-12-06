(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/regression-tests/provenance_fallback_ikinds.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* A with-bounds annotation takes the ikind route. *)
type 'a t : immutable_data with 'a = 'a ref
[%%expect.error {|
File "_", line 1, characters 0-43:
Error: This type definition does not satisfy its kind annotation
         immutable_data with 'a,
       because ref is not mod immutable.
|}]

(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* From testsuite/tests/quotation/typing/quotes_splices/moregen.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

#syntax quotations on

(* Some obvious cases with misplaced quotes/splices *)

(* error -- quote missing on expr's argument in signature *)
module M : sig
  val e : ('a -> unit) expr
end = struct
  let e = <[ fun x -> () ]>
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val e : <[$('a) -> unit]> expr end
       is not included in
         sig val e : ('a -> unit) expr end
       Values do not match:
         val e : <[$('a) -> unit]> expr
       is not included in
         val e : ('a -> unit) expr
       The type <[$('a) -> unit]> expr is not compatible with the type
         ('b -> unit) expr
       Type $('a) -> unit is not compatible with type $('b -> unit)
       File "<phrase_0>", line 1, characters 2-27: Expected declaration
       File "<phrase_0>", line 3, characters 6-7: Actual declaration
|}]

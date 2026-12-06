(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/enrich_typedecl.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module rec E : sig
  type 'a t = [> `Foo ] as 'a
end = struct
  type 'a t = A of 'a | B

  let f (x : _ t) =
    match x with
    | A _ -> ()
    | B -> ()
end
[%%expect.error {|
File "_", lines 2-9, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a E.t = A of 'a | B val f : 'a t -> unit end
       is not included in
         sig type 'a t = 'a constraint 'a = [> `Foo ] end
       Type declarations do not match:
         type 'a t = 'a E.t = A of 'a | B
       is not included in
         type 'a t = 'a constraint 'a = [> `Foo ]
       Their parameters differ:
       The type 'a is not equal to the type [> `Foo ]
       File "<phrase_0>", line 1, characters 2-29: Expected declaration
       File "<phrase_0>", line 3, characters 2-25: Actual declaration
|}]
;;


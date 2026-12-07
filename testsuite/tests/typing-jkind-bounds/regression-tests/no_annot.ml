(* TEST
 flags = "-extension small_numbers -no-ikinds";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ('a : value_or_null) aliased_t : value_or_null mod aliased =
  { aliased : 'a }
[@@unboxed]

[%%expect.error {|
Lines 1-3, characters 0-11:
1 | type ('a : value_or_null) aliased_t : value_or_null mod aliased =
2 |   { aliased : 'a }
3 | [@@unboxed]
Error: The kind of type "aliased_t" is
           value_or_null mod everything mod dynamic with 'a
         because it's an @@unboxed record type.
       But the kind of type "aliased_t" must be a subkind of
           value_or_null mod aliased
         because of the annotation on the declaration of the type aliased_t.
|}]
[%%expect.type {|
|}]

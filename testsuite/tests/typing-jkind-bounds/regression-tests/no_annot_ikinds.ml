(* TEST
 flags = "-extension small_numbers";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type ('a : value_or_null) aliased_t : value_or_null mod aliased =
  { aliased : 'a }
[@@unboxed]
[%%expect.error {|
Lines 3-5, characters 0-11:
3 | type ('a : value_or_null) aliased_t : value_or_null mod aliased =
4 |   { aliased : 'a }
5 | [@@unboxed]
Error: This type definition does not satisfy its kind annotation
         value_or_null mod aliased,
       because 'a is not mod aliased.
|}]
[%%expect.type {|

|}]

(* TEST
 flags = "-extension small_numbers";
 oxpect;
*)

type ('a : value_or_null) aliased_t : value_or_null mod aliased =
  { aliased : 'a }
[@@unboxed]

[%%expect.error {|
File "_", lines 1-2, characters 0-11:
Error: This type definition does not satisfy its kind annotation
         value_or_null mod aliased,
       because 'a is not mod aliased.
|}]
[%%expect.type {|
|}]

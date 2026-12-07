(* TEST
 flags = "-extension small_numbers -no-ikinds";
 oxpect;
*)

type ('a : value_or_null) aliased_t : value_or_null mod aliased =
  { aliased : 'a }
[@@unboxed]

[%%expect.error {|
File "_", lines 1-2, characters 0-11:
Error: The kind of type aliased_t is 
           value_or_null mod everything mod dynamic with 'a
         because it's an @@unboxed record type.
       But the kind of type aliased_t must be a subkind of 
           value_or_null mod aliased
         because of the annotation on the declaration of the type aliased_t.
|}]
[%%expect.type {|
|}]

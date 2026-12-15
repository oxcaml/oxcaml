(* TEST
 expect;
*)

(* An identity primitive cannot be declared at types whose layouts differ, so
   such a declaration never reaches the check of the types of words in Cmm. *)

external int64_of_value : string -> int64_u = "%identity"
[%%expect{|
Line 1, characters 26-43:
1 | external int64_of_value : string -> int64_u = "%identity"
                              ^^^^^^^^^^^^^^^^^
Error: The primitive [%identity] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external value_of_int64 : int64_u -> string = "%obj_magic"
[%%expect{|
Line 1, characters 26-43:
1 | external value_of_int64 : int64_u -> string = "%obj_magic"
                              ^^^^^^^^^^^^^^^^^
Error: The primitive [%obj_magic] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external opaque_int64_of_value : string -> int64_u = "%opaque"
[%%expect{|
Line 1, characters 33-50:
1 | external opaque_int64_of_value : string -> int64_u = "%opaque"
                                     ^^^^^^^^^^^^^^^^^
Error: The primitive [%opaque] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

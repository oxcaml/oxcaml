(* TEST
 oxpect;
*)

type t = int
module M : sig type t end with type t = [`T of t] =
struct
  type t = [`T of t]
end;;

[%%expect.error {|
File "_", lines 1-3, characters 0-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = [ `T of t ] end
       is not included in
         sig type t = [ `T of t ] end
       Type declarations do not match:
         type t = [ `T of t/2 ]
       is not included in
         type t = [ `T of t/1 ]
       The type [ `T of t/1 ] is not equal to the type [ `T of t/2 ]
       Type t/1 = [ `T of t/1 ] is not equal to type t/2 = int
       Types for tag `T are incompatible
       File "<phrase_1>", line 2, characters 2-20:
         Definition of type t/1
       File "<phrase_0>", line 1, characters 0-12:
         Definition of type t/2
       File "<phrase_1>", line 1, characters 31-49: Expected declaration
       File "<phrase_1>", line 2, characters 2-20: Actual declaration
|}]
[%%expect.type {|
|}]

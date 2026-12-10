(* TEST
 oxpect;
*)

type t = ..;;

module M : sig type t += E | F end = struct type t += E | F of int end;;
[%%expect.error {|
File "_", line 1, characters 37-70:
Error: Signature mismatch:
       Modules do not match:
         sig type t += E | F of int  end
       is not included in
         sig type t += E | F  end
       Extension declarations do not match:
         type t += F of int
       is not included in
         type t += F
       Constructors do not match:
         F of int
       is not the same as:
         F
       They have different arities.
       File "<phrase_1>", line 1, characters 27-30: Expected declaration
       File "<phrase_1>", line 1, characters 56-66: Actual declaration
|}]
[%%expect.type {|
|}];;

module M1 : sig type t += A end = struct type t += private A end;;
[%%expect.error {|
File "_", line 1, characters 34-64:
Error: Signature mismatch:
       Modules do not match:
         sig type t += private A end
       is not included in
         sig type t += A end
       Extension declarations do not match:
         type t += private A
       is not included in
         type t += A
       Private extension constructor(s) would be revealed.
       File "<phrase_2>", line 1, characters 26-27: Expected declaration
       File "<phrase_2>", line 1, characters 59-60: Actual declaration
|}]
[%%expect.type {|
|}];;

module M2 : sig type t += A end = struct type t += private A | B end;;
[%%expect.error {|
File "_", line 1, characters 34-68:
Error: Signature mismatch:
       Modules do not match:
         sig type t += private A | B  end
       is not included in
         sig type t += A end
       Extension declarations do not match:
         type t += private A
       is not included in
         type t += A
       Private extension constructor(s) would be revealed.
       File "<phrase_3>", line 1, characters 26-27: Expected declaration
       File "<phrase_3>", line 1, characters 59-60: Actual declaration
|}]
[%%expect.type {|
|}];;

(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type t = ..;;

module M : sig type t += E | F end = struct type t += E | F of int end;;
[%%expect.error {|
Line 3, characters 37-70:
3 | module M : sig type t += E | F end = struct type t += E | F of int end;;
                                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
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
         "F of int"
       is not the same as:
         "F"
       They have different arities.
|}]
[%%expect.type {|
type t = ..
|}];;

module M1 : sig type t += A end = struct type t += private A end;;
[%%expect.error {|
Line 1, characters 34-64:
1 | module M1 : sig type t += A end = struct type t += private A end;;
                                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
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
|}]
[%%expect.type {|
|}];;

module M2 : sig type t += A end = struct type t += private A | B end;;
[%%expect.error {|
Line 1, characters 34-68:
1 | module M2 : sig type t += A end = struct type t += private A | B end;;
                                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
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
|}]
[%%expect.type {|
|}];;

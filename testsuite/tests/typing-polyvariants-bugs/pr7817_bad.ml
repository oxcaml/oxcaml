(* TEST
 oxpect;
*)

let r = ref None
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: The type of this expression,
       ([< `A of '_weak2 | `B of '_weak3 ] as '_weak1) option ref,
       contains the non-generalizable type variable(s): '_weak2, '_weak3,
       '_weak1. (see manual section 6.1.2)
|}]

module M : sig
  val write : ([< `A of string | `B of int ] -> unit)
end = struct
  let write x =
    match x with `A _ | `B _ -> r := Some x
end
[%%expect.error {|
File "_", lines 2-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           val write :
             ([< `A of '_weak2 | `B of '_weak3 ] as '_weak1) -> unit
         end
       is not included in
         sig val write : [< `A of string | `B of int ] -> unit end
       Values do not match:
         val write : ([< `A of '_weak2 | `B of '_weak3 ] as '_weak1) -> unit
       is not included in
         val write : [< `A of string | `B of int ] -> unit
       The type ([< `A of '_weak2 | `B of '_weak3 ] as '_weak1) -> unit
       is not compatible with the type [< `A of string | `B of int ] -> unit
       Type [< `A of '_weak2 | `B of '_weak3 ] as '_weak1
       is not compatible with type [< `A of string | `B of int ]
       File "<phrase_1>", line 1, characters 2-53: Expected declaration
       File "<phrase_1>", line 3, characters 6-11: Actual declaration
|}]
[%%expect.type {|
|}]

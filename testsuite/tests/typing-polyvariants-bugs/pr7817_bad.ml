(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let r = ref None

module M : sig
  val write : ([< `A of string | `B of int ] -> unit)
end = struct
  let write x =
    match x with `A _ | `B _ -> r := Some x
end
[%%expect.error {|
Lines 7-10, characters 6-3:
 7 | ......struct
 8 |   let write x =
 9 |     match x with `A _ | `B _ -> r := Some x
10 | end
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
       The type "([< `A of '_weak2 | `B of '_weak3 ] as '_weak1) -> unit"
       is not compatible with the type "[< `A of string | `B of int ] -> unit"
       Type "[< `A of '_weak2 | `B of '_weak3 ] as '_weak1"
       is not compatible with type "[< `A of string | `B of int ]"

Line 3, characters 4-5:
3 | let r = ref None
        ^
Error: The type of this expression,
       "([< `A of '_weak2 | `B of '_weak3 ] as '_weak1) option ref",
       contains the non-generalizable type variable(s): "'_weak2", "'_weak3",
       "'_weak1". (see manual section 6.1.2)
|}]

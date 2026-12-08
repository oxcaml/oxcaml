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
             ([< `A of '_weak3 | `B of '_weak4 ] as '_weak2) -> unit
         end
       is not included in
         sig val write : [< `A of string | `B of int ] -> unit end
       Values do not match:
         val write : ([< `A of '_weak3 | `B of '_weak4 ] as '_weak2) -> unit
       is not included in
         val write : [< `A of string | `B of int ] -> unit
       The type "([< `A of '_weak3 | `B of '_weak4 ] as '_weak2) -> unit"
       is not compatible with the type "[< `A of string | `B of int ] -> unit"
       Type "[< `A of '_weak3 | `B of '_weak4 ] as '_weak2"
       is not compatible with type "[< `A of string | `B of int ]"
|}]
[%%expect.type {|
val r : '_weak1 option ref
|}]

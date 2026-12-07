(* TEST
 flags = "-verbose-types";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module M : sig
  val f : int -> bool -> char
end = struct
  let f () _ = ()
end
[%%expect.error {|
Lines 5-7, characters 6-3:
5 | ......struct
6 |   let f () _ = ()
7 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a : '_representable_layout_1). unit -> 'a -> unit end
       is not included in
         sig val f : int -> bool -> char end
       Values do not match:
         val f : ('a : '_representable_layout_1). unit -> 'a -> unit
       is not included in
         val f : int -> bool -> char
       The type "unit -> 'a -> unit" is not compatible with the type
         "int -> bool -> char"
       Type "unit" is not compatible with type "int"
|}]
[%%expect.type {|

|}]

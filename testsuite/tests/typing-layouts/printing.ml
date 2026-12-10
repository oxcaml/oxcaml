(* TEST
 flags = "-verbose-types";
 oxpect;
*)

module M : sig
  val f : int -> bool -> char
end = struct
  let f () _ = ()
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a : '_representable_layout_1). unit -> 'a -> unit end
       is not included in
         sig val f : int -> bool -> char end
       Values do not match:
         val f : ('a : '_representable_layout_1). unit -> 'a -> unit
       is not included in
         val f : int -> bool -> char
       The type unit -> 'a -> unit is not compatible with the type
         int -> bool -> char
       Type unit is not compatible with type int
       File "<phrase_0>", line 1, characters 2-29: Expected declaration
       File "<phrase_0>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

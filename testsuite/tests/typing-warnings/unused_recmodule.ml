(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

[@@@ocaml.warning "+a"]

module M : sig end = struct
  module rec Foo : sig
    type t
    val create : Bar.t -> t
  end = struct
    type t = unit

    let create _ = ()
  end

  and Bar : sig
    type t
  end = struct
    type t = unit
  end

  let _ = Foo.create
end;;
[%%expect.warn {|
Line 16, characters 4-10:
16 |     type t
         ^^^^^^
Warning 34 [unused-type-declaration]: unused type "t".
|}]
[%%expect.type {|
module M : sig end
|}];;

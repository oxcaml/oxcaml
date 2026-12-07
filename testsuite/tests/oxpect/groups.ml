(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* Expectations are about the items since the previous expectations, and
   lines are numbered from the first of them, also in the locations of
   sub-messages. The [@@@oxpect.stop_after] isn't one of them. *)

module X : sig
  val x : int [@@alert foo "Foo!"]
end = struct
  let x = 0
end;;

module Y : sig val x : int end = X
[%%expect.warn {|
Line 7, characters 33-34:
7 | module Y : sig val x : int end = X
                                     ^
Alert foo: x
Foo!
Line 2, characters 2-34:
2 |   val x : int [@@alert foo "Foo!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 7, characters 15-26:
7 | module Y : sig val x : int end = X
                   ^^^^^^^^^^^
  Expected signature
|}]

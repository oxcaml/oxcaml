(* TEST
 oxpect.type;
*)

(* A warning emitted while printing an item's [%%expect.type] (here warning
   63, as Lexing.position prints as lexing_position, which the first item
   defines) belongs to that item. *)

type lexing_position = int
[%%expect.type {|
type lexing_position = int
|}]

let f ~(call_pos:[%call_pos]) () = ()
[%%expect.type {|
val f : call_pos:[%call_pos] -> unit -> unit
|}]
[%%expect.warn {|
File "_", line 1:
Warning 63 [erroneous-printed-signature]: The printed interface differs from
  the inferred interface. The inferred interface contained items which could
  not be printed properly due to name collisions between identifiers.
  File "<phrase_0>", line 1, characters 0-26:
  Definition of type lexing_position/1
File "_none_", line 1:
  Definition of type lexing_position/2
  Beware that this warning is purely informational and will not catch all
  instances of erroneous printed interface.
|}]

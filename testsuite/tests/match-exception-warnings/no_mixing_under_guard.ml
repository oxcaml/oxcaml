(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]
exception Exit

let r = ref ""

let guarded f =
  match f () with
  | true | exception Exit when r := "hello"; true -> !r
  | _ -> "other"
;;
[%%expect.error {|
Line 8, characters 4-25:
8 |   | true | exception Exit when r := "hello"; true -> !r
        ^^^^^^^^^^^^^^^^^^^^^
Error: Mixing value and exception patterns under when-guards is not supported.
|}]
[%%expect.type {|

exception Exit
val r : string ref
|}]

(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
exception Exit

let r = ref ""

let guarded f =
  match f () with
  | true | exception Exit when r := "hello"; true -> !r
  | _ -> "other"
;;

[%%expect.error {|
Line 3, characters 4-25:
3 |   | true | exception Exit when r := "hello"; true -> !r
        ^^^^^^^^^^^^^^^^^^^^^
Error: Mixing value and exception patterns under when-guards is not supported.
|}]
[%%expect.type {|
|}]

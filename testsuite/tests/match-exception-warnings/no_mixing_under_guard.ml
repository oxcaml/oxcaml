(* TEST
 oxpect;
*)
exception Exit

let r = ref ""

let guarded f =
  match f () with
  | true | exception Exit when r := "hello"; true -> !r
  | _ -> "other"
;;

[%%expect.error {|
File "_", line 2, characters 4-25:
Error: Mixing value and exception patterns under when-guards is not supported.
|}]
[%%expect.type {|
|}]

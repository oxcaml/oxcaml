(* TEST
 oxpect;
*)

(* From testsuite/tests/match-exception-warnings/no_mixing_under_guard.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)
exception Exit
[%%expect.type {|
exception Exit
|}]

let r = ref ""
[%%expect.type {|
val r : string ref
|}]

let guarded f =
  match f () with
  | true | exception Exit when r := "hello"; true -> !r
  | _ -> "other"
[%%expect.error {|
File "_", line 2, characters 4-25:
Error: Mixing value and exception patterns under when-guards is not supported.
|}]
;;



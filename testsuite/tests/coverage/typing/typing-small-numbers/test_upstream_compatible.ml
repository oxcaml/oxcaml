(* TEST
 flags = "-extension-universe upstream_compatible";
 oxpect;
*)

(* From testsuite/tests/typing-small-numbers/test_upstream_compatible.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let _ = 1.0s
[%%expect.error {|
File "_", line 1, characters 8-12:
Error: Found 32-bit float literal 1.0s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
;;

let () = ignore #0xc.d5e6fp+1_24s
[%%expect.error {|
File "_", line 1, characters 16-33:
Error: Found 32-bit float literal #0xc.d5e6fp+1_24s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
;;

let f : ('a : bits16). 'a -> 'a = fun x -> x
[%%expect.type {|
val f : ('a : bits16). 'a -> 'a
|}]

let f () = #'a'
[%%expect.error {|
File "_", line 1, characters 11-15:
Error: Found untagged char literal #'a', but char# is not enabled. You must enable -extension small_numbers to use this feature.
|}]
;;

let _ = 1s
[%%expect.error {|
File "_", line 1, characters 8-10:
Error: Found 8-bit int literal 1s, but int8 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
;;

let _ = 1S
[%%expect.error {|
File "_", line 1, characters 8-10:
Error: Found 16-bit int literal 1S, but int16 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
;;

let _ = #1s
[%%expect.error {|
File "_", line 1, characters 8-11:
Error: Found 8-bit int literal #1s, but int8 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
;;

let _ = #1S
[%%expect.error {|
File "_", line 1, characters 8-11:
Error: Found 16-bit int literal #1S, but int16 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
;;

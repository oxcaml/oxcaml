(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/datatype_manifests.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t = int * int = { foo : string }
[%%expect.error {|
File "_", line 1, characters 0-37:
Error: This variant or record definition does not match that of type
         int * int
|}]
;;


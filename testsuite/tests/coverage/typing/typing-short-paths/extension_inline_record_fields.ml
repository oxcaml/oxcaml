(* TEST
 flags = "-short-paths";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-short-paths/extension_inline_record_fields.ml, an expect test. *)

(* Under -short-paths, a field that the inline record of an extension
   constructor doesn't have is reported against the constructor. *)

type e = ..
[%%expect.type {|
type e = ..
|}]
type e += C of { x : int }
[%%expect.type {|
type e += C of { x : int; }
|}]


let f (C r) = r.y
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: The field y is not part of the record argument for the C constructor
|}]


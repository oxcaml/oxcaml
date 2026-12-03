(* TEST
 flags = "-no-extension layouts";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/annotations_need_extension.ml, an expect test. *)

(* Kind annotations other than the default [value] need the layouts
   extension... *)
type t : float64
[%%expect.error {|
File "_", line 1, characters 9-16:
Error: The appropriate layouts extension is not enabled.
       You must enable -extension layouts to use this feature.
|}]


(* ... and so does [value] itself, written explicitly. *)
type ('a : value) u
[%%expect.error {|
File "_", line 1, characters 11-16:
Error: The appropriate layouts extension is not enabled.
       You must enable -extension layouts to use this feature.
|}]


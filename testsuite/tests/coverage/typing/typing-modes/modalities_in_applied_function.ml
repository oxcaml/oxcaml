(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modes/modalities_in_applied_function.ml, an expect test. *)

(* The error for a function applied to too many arguments describes the
   function, which may contain a module with modalities. *)

let _ =
  (let module M : sig val x : int @@ portable end = struct let x = 1 end in
   fun (y : int) -> y) 1 2
[%%expect.error {|
File "_", lines 1-2, characters 2-26:
Error: This function has type int -> int
       It is applied to too many arguments
File "_", line 2, characters 25-26:
  This extra argument is not expected.
|}]


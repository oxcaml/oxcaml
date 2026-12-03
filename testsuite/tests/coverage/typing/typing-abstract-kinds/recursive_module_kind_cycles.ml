(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds/recursive_module_kind_cycles.ml, an expect test. *)

(* A kind whose definition reaches a cycle that it is not part of: the cycle is
   reported for the kinds in it. *)
module rec M : sig
  kind_ a = M.b
  kind_ b = M.c
  kind_ c = M.b
end = M
[%%expect.error {|
File "_", lines 1-4, characters 0-7:
Error: The kind M.b is cyclic:
         M.b = M.c,
         M.c = M.b
|}]


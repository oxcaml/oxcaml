(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-zero-alloc/ignore_in_structure.ml, an expect test. *)

(* A [@zero_alloc ignore] binding has no zero_alloc attribute in the
   signature of its structure. *)
module M = struct
  let[@zero_alloc ignore] f x = x
end
[%%expect.type {|
module M : sig val f : 'a -> 'a end
|}]


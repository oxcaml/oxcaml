(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/constructor_of_other_type.ml, an expect test. *)

(* A qualified constructor of another type than the expected one. *)

module M = struct type t = A end
[%%expect.type {|
module M : sig type t = A end
|}]
type u = B
[%%expect.type {|
type u = B
|}]
let _ : u = M.A
[%%expect.error {|
File "_", line 1, characters 12-15:
Error: The constructor M.A belongs to the variant type M.t
       but a constructor was expected belonging to the variant type u
|}]


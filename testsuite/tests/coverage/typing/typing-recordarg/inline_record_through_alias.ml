(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recordarg/inline_record_through_alias.ml, an expect test. *)

(* The inline record of a constructor reached through a module alias is the
   inline record of the constructor of the aliased module: it can be passed
   to the constructor reached directly. *)

module M = struct type t = A of { x : int } end
[%%expect.type {|
module M : sig type t = A of { x : int; } end
|}]
module N = M
[%%expect.type {|
module N = M
|}]
let f (N.A r) = M.A r
[%%expect.type {|
val f : N.t -> M.t
|}]


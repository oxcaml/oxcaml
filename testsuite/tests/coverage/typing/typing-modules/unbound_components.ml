(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/unbound_components.ml, an expect test. *)

(* Components that a module doesn't have, and modules that can't be
   applied or projected. *)

module M = struct end
[%%expect.type {|
module M : sig end
|}]


class c = object inherit M.c end
[%%expect.error {|
File "_", line 1, characters 25-28:
Error: Unbound class M.c
|}]


class type ct = M.ct
[%%expect.error {|
File "_", line 1, characters 16-20:
Error: Unbound class type M.ct
|}]


type t : M.k
[%%expect.error {|
File "_", line 1, characters 9-12:
Error: Unbound kind M.k
|}]


type t = M(M).t
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The module M is a structure, it cannot be applied
|}]


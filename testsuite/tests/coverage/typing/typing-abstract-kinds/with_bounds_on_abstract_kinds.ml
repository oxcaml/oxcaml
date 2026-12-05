(* TEST
 flags = "-no-ikinds";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds/with_bounds_on_abstract_kinds.ml, an expect test. *)

(* With-bounds on a kind with an abstract base [k]. As the mod-bounds of [k]
   are unknown, [k with 'a] is [k], which is not below any kind with
   mod-bounds. *)

kind_ k


type 'a t : k with 'a
[%%expect.type {|
type 'a t : k with 'a
|}]
type 'a u : any mod portable = 'a t
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: The kind of type 'a t is k with 'a
         because of the definition of t at file "<phrase_1>", line 1, characters 0-21.
       But the kind of type 'a t must be a subkind of any mod portable
         because of the definition of u at file "<phrase_2>", line 1, characters 0-35.
|}]


module F (M : sig type 'a t : k with 'a end) :
  sig type 'a t : k mod external_ end = M
[%%expect.error {|
File "_", line 1, characters 40-41:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a M.t end
       is not included in
         sig type 'a t : k mod external_ end
       Type declarations do not match:
         type 'a t = 'a M.t
       is not included in
         type 'a t : k mod external_
       The kind of the first is k with 'a
         because of the definition of t at file "<phrase_3>", line 1, characters 18-39.
       But the kind of the first must be a subkind of k mod external_
         because of the definition of t at file "<phrase_3>", line 1, characters 6-33.
       File "<phrase_3>", line 1, characters 6-33: Expected declaration
       File "<phrase_3>", line 1, characters 18-39: Actual declaration
|}]


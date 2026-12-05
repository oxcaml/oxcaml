(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recmod/unrolling_depth.ml, an expect test. *)

(* Each implementation in a recursive group is checked against its signature
   with the other modules unrolled to their actual types, to a depth of up to
   the number of modules. Here, [A.t = B.t] needs two unrollings: [B.t] is
   [C.t] and [C.t] is [int]. *)
module rec A : sig type t = B.t end = struct type t = int end
and B : sig type t end = struct type t = C.t end
and C : sig type t end = struct type t = int end
[%%expect.type {|
module rec A : sig type t = B.t end
and B : sig type t end
and C : sig type t end
|}]


(* An error is reported once the deepest check fails. *)
module rec A : sig val x : int end = struct let x = "a" end
and B : sig end = struct end
[%%expect.error {|
File "_", line 1, characters 37-59:
Error: Signature mismatch:
       Modules do not match:
         sig val x : string end
       is not included in
         sig val x : int end
       Values do not match: val x : string is not included in val x : int
       The type string is not compatible with the type int
       File "<phrase_1>", line 1, characters 19-30: Expected declaration
       File "<phrase_1>", line 1, characters 48-49: Actual declaration
|}]


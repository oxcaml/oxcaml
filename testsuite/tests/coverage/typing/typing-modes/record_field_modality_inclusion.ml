(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modes/record_field_modality_inclusion.ml, an expect test. *)

(* Record fields in a structure and its signature must have the same
   modalities. *)
module M : sig
  type t = { x : int -> int }
end = struct
  type t = { x : int -> int @@ portable }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { x : int -> int @@ portable; } end
       is not included in
         sig type t = { x : int -> int; } end
       Type declarations do not match:
         type t = { x : int -> int @@ portable; }
       is not included in
         type t = { x : int -> int; }
       Fields do not match:
         x : int -> int @@ portable;
       is not the same as:
         x : int -> int;
       The first is portable and the second is not.
       File "<phrase_0>", line 1, characters 2-29: Expected declaration
       File "<phrase_0>", line 3, characters 2-41: Actual declaration
|}]


(* TEST
   flags = "-extension layouts_alpha";
   flags += " -w -53";
   oxpect;
*)

(* From testsuite/tests/atomic-locs/mixed_records.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Module interface checking also works for atomic fields in mixed records. *)
module Wrong1 = (struct
  type t = { mutable x : int; y: int64_u }
end : sig
  (* adding an 'atomic' attribute missing in the implementation: invalid. *)
  type t = { mutable x : int [@atomic]; y: int64_u }
end)
[%%expect.error {|
File "_", lines 1-2, characters 17-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { mutable x : int; y : int64_u; } end
       is not included in
         sig type t = { mutable x : int [@atomic]; y : int64_u; } end
       Type declarations do not match:
         type t = { mutable x : int; y : int64_u; }
       is not included in
         type t = { mutable x : int [@atomic]; y : int64_u; }
       Fields do not match:
         mutable x : int;
       is not the same as:
         mutable x : int [@atomic];
       The second is atomic and the first is not.
       File "<phrase_0>", line 4, characters 2-52: Expected declaration
       File "<phrase_0>", line 1, characters 2-42: Actual declaration
|}]
;;

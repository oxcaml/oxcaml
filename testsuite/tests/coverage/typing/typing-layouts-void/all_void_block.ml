(* TEST
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-void/all_void_block.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Inclusion must not conflate immediate and block all-void constructors. *)
module M : sig
  type t = A of unit#
end = struct
  type t = A of unit# [@immediate_all_void_constructor]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of unit# [@immediate_all_void_constructor] end
       is not included in
         sig type t = A of unit# end
       Type declarations do not match:
         type t = A of unit# [@immediate_all_void_constructor]
       is not included in
         type t = A of unit#
       Constructors do not match:
         A of unit#
       is not the same as:
         A of unit#
       The first is annotated with [@immediate_all_void_constructor] and the second isn't.
       File "<phrase_0>", line 1, characters 2-21: Expected declaration
       File "<phrase_0>", line 3, characters 2-55: Actual declaration
|}]

module M : sig
  type t = A of unit# [@immediate_all_void_constructor]
end = struct
  type t = A of unit#
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of unit# end
       is not included in
         sig type t = A of unit# [@immediate_all_void_constructor] end
       Type declarations do not match:
         type t = A of unit#
       is not included in
         type t = A of unit# [@immediate_all_void_constructor]
       Constructors do not match:
         A of unit#
       is not the same as:
         A of unit#
       The second is annotated with [@immediate_all_void_constructor] and the first isn't.
       File "<phrase_1>", line 1, characters 2-55: Expected declaration
       File "<phrase_1>", line 3, characters 2-21: Actual declaration
|}]

(* Constructor shapes can mismatch before any other inclusion error when the
   layout-mismatched type comes later in a recursive group. *)
module M : sig
  type t = A of v
  and v : value
end = struct
  type t = A of v
  and v = unit#
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of v and v = unit# end
       is not included in
         sig type t = A of v and v end
       Type declarations do not match:
         type t = A of v
       is not included in
         type t = A of v
       Constructors do not match:
         A of v
       is not the same as:
         A of v
       Their internal representations differ:
       This is likely caused by a layout mismatch in a later definition.
       File "<phrase_2>", line 1, characters 2-17: Expected declaration
       File "<phrase_2>", line 4, characters 2-17: Actual declaration
|}]

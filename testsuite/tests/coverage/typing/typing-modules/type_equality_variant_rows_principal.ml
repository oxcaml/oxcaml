(* TEST
 flags += " -principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/type_equality_variant_rows.ml, with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Absent tags must be absent on both sides. *)
module M : sig type 'a t = 'a constraint 'a = ([< `A | `B ] as 'b) * ([< `A] as 'b) end =
  struct type 'a t = 'a constraint 'a = ([< `A | `B ] as 'b) * ([< `A] as 'b) end
[%%expect.type {|
module M : sig type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b end
|}]

module M : sig type 'a t = 'a constraint 'a = ([< `A | `B ] as 'b) * ([< `A] as 'b) end =
  struct type 'a t = 'a constraint 'a = [< `A | `B ] * [< `A | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-71:
Error: Signature mismatch:
       Modules do not match:
         sig
           type 'a t = 'a
             constraint 'a = ([< `A | `B ] as 'b) * ([< `A | `B ] as 'c)
         end
       is not included in
         sig type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b end
       Type declarations do not match:
         type 'a t = 'a
           constraint 'a = ([< `A | `B ] as 'b) * ([< `A | `B ] as 'c)
       is not included in
         type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b
       Their parameters differ:
       The type [< `A | `B ] * [< `A | `B ] is not equal to the type
         ([< `A ] as 'a) * 'a
       The second variant type does not allow tag(s) `B
       File "<phrase_1>", line 1, characters 15-83: Expected declaration
       File "<phrase_1>", line 1, characters 9-67: Actual declaration
|}]

module M : sig type 'a t = 'a constraint 'a = [< `A | `B ] * [< `A | `B ] end =
  struct type 'a t = 'a constraint 'a = ([< `A | `B ] as 'b) * ([< `A] as 'b) end
[%%expect.error {|
File "_", line 1, characters 2-81:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b end
       is not included in
         sig
           type 'a t = 'a
             constraint 'a = ([< `A | `B ] as 'b) * ([< `A | `B ] as 'c)
         end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b
       is not included in
         type 'a t = 'a
           constraint 'a = ([< `A | `B ] as 'b) * ([< `A | `B ] as 'c)
       Their parameters differ:
       The type ([< `A ] as 'a) * 'a is not equal to the type
         [< `A | `B ] * [< `A | `B ]
       The first variant type does not allow tag(s) `B
       File "<phrase_2>", line 1, characters 15-73: Expected declaration
       File "<phrase_2>", line 1, characters 9-77: Actual declaration
|}]

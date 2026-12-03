(* TEST
 flags += " -principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/private_row_absent_tags.ml, with -principal,
   as the expect tool also runs it: the items of it that reach code that no
   other test in stage 1 reaches, converted to oxpect. *)

(* A constraint can make tags of a private row type absent: here [`B] is
   absent from [v = private [< `A | `B ] as 'a constraint 'a = [< `A ]],
   which is [private [< `A ]]. Absent tags are compared like missing ones. *)

(* CR-someday: the tags reported as "only present" in one declaration are
   only present in the other one (as in [inclusion_errors.ml]). *)

(* A present tag of the first type is absent from the second. *)
module Q1 : sig
  type v = private [< `A | `B ] as 'a constraint 'a = [< `A ]
end = struct
  type v = [ `A | `B ]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type v = [ `A | `B ] end
       is not included in
         sig type v = private [< `A ] end
       Type declarations do not match:
         type v = [ `A | `B ]
       is not included in
         type v = private [< `A ]
       The constructor B is only present in the second declaration.
       File "<phrase_0>", line 1, characters 2-61: Expected declaration
       File "<phrase_0>", line 3, characters 2-22: Actual declaration
|}]

(* A possible tag of the first type is absent from the second. *)
module Q2 : sig
  type v = private [< `A | `B ] as 'a constraint 'a = [< `A ]
end = struct
  type v = private [< `A | `B ]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type v = private [< `A | `B ] end
       is not included in
         sig type v = private [< `A ] end
       Type declarations do not match:
         type v = private [< `A | `B ]
       is not included in
         type v = private [< `A ]
       The constructor B is only present in the second declaration.
       File "<phrase_1>", line 1, characters 2-61: Expected declaration
       File "<phrase_1>", line 3, characters 2-31: Actual declaration
|}]

(* A tag required by the second type is absent from the first. *)
module Q3 : sig
  type v = private [< `A | `B > `B ]
end = struct
  type v = private [< `A | `B ] as 'a constraint 'a = [< `A ]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type v = private [< `A ] end
       is not included in
         sig type v = private [< `A | `B > `B ] end
       Type declarations do not match:
         type v = private [< `A ]
       is not included in
         type v = private [< `A | `B > `B ]
       The constructor B is only present in the first declaration.
       File "<phrase_2>", line 1, characters 2-36: Expected declaration
       File "<phrase_2>", line 3, characters 2-61: Actual declaration
|}]

(* A tag absent from the first type may be absent from the second. *)
module Q4 : sig
  type v = private [< `A | `B ]
end = struct
  type v = private [< `A | `B ] as 'a constraint 'a = [< `A ]
end
[%%expect.type {|
module Q4 : sig type v = private [< `A | `B ] end
|}]

(* TEST
 flags = "-extension layouts_beta";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-unboxed-types/test.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Check unboxable types *)
type t4 = C [@@ocaml.unboxed]
[%%expect.error {|
File "_", line 1, characters 0-29:
Error: This type cannot be unboxed because its constructor has no argument.
|}]
;;

type t5 = D of int * string [@@ocaml.unboxed]
[%%expect.error {|
File "_", line 1, characters 0-45:
Error: This type cannot be unboxed because
       its constructor has more than one argument.
|}]
;;

type t7 = I of string | J of bool [@@ocaml.unboxed]
[%%expect.error {|
File "_", line 1, characters 0-51:
Error: This type cannot be unboxed because it has more than one constructor.
|}]

type t8 = { h : bool; i : int } [@@ocaml.unboxed]
[%%expect.error {|
File "_", line 1, characters 0-49:
Error: This type cannot be unboxed because it has more than one field.
|}]
;;

type t9 = K of { j : string; l : int } [@@ocaml.unboxed]
[%%expect.error {|
File "_", line 1, characters 0-56:
Error: This type cannot be unboxed because
       its constructor has more than one field.
|}]
;;

module M' : sig
  type t = A of string [@ocaml.unboxed]
end = struct
  type t = A of string [@@ocaml.unboxed]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of string [@@unboxed] end
       is not included in
         sig type t = A of string end
       Type declarations do not match:
         type t = A of string [@@unboxed]
       is not included in
         type t = A of string
       Their internal representations differ:
       the first declaration uses unboxed representation.
       Hint: the second declaration has [@unboxed]. Did you mean [@@unboxed]?
       File "<phrase_5>", line 1, characters 2-39: Expected declaration
       File "<phrase_5>", line 3, characters 2-40: Actual declaration
|}]
;;

module N : sig
  type t = A of string [@@ocaml.unboxed]
end = struct
  type t = A of string
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of string end
       is not included in
         sig type t = A of string [@@unboxed] end
       Type declarations do not match:
         type t = A of string
       is not included in
         type t = A of string [@@unboxed]
       Their internal representations differ:
       the second declaration uses unboxed representation.
       File "<phrase_6>", line 1, characters 2-40: Expected declaration
       File "<phrase_6>", line 3, characters 2-22: Actual declaration
|}]
;;

module O : sig
  type t = { f : string }
end = struct
  type t = { f : string } [@@ocaml.unboxed]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { f : string; } [@@unboxed] end
       is not included in
         sig type t = { f : string; } end
       Type declarations do not match:
         type t = { f : string; } [@@unboxed]
       is not included in
         type t = { f : string; }
       Their internal representations differ:
       the first declaration uses unboxed representation.
       File "<phrase_7>", line 1, characters 2-25: Expected declaration
       File "<phrase_7>", line 3, characters 2-43: Actual declaration
|}]
;;

module M : sig
  type t = #{ a : string }
end = struct
  type t = { a : string }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { a : string; } end
       is not included in
         sig type t = #{ a : string; } end
       Type declarations do not match:
         type t = { a : string; }
       is not included in
         type t = #{ a : string; }
       The first is a record, but the second is an unboxed record.
       File "<phrase_8>", line 1, characters 2-26: Expected declaration
       File "<phrase_8>", line 3, characters 2-25: Actual declaration
|}]

module M : sig
  (* the error on r gets reported first, since r's definition occurs first,
     but the real issue is that t is not bits64 in the struct. *)
  type r = { r : #(t * s) }
  and t : bits64
  and s
end = struct
  type r = { r : #(t * s) }
  and t
  and s
end
[%%expect.error {|
File "_", lines 6-10, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type r = { r : #(t * s); } and t and s end
       is not included in
         sig type r = { r : #(t * s); } and t : bits64 and s end
       Type declarations do not match:
         type r = { r : #(t * s); }
       is not included in
         type r = { r : #(t * s); }
       Their internal representations differ:
       This is likely caused by a layout mismatch in a later definition.
       File "<phrase_9>", line 3, characters 2-27: Expected declaration
       File "<phrase_9>", line 7, characters 2-27: Actual declaration
|}]

(* should fail because the compiler knows that t is actually float and
   optimizes the record's representation *)
module S : sig
  type t
  type u = { f1 : t; f2 : t }
end = struct
  type t = A of float [@@ocaml.unboxed]
  type u = { f1 : t; f2 : t }
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of float [@@unboxed] type u = { f1 : t; f2 : t; } end
       is not included in
         sig type t type u = { f1 : t; f2 : t; } end
       Type declarations do not match:
         type u = { f1 : t; f2 : t; }
       is not included in
         type u = { f1 : t; f2 : t; }
       Their internal representations differ:
       the first declaration uses unboxed float representation.
       File "<phrase_10>", line 2, characters 2-29: Expected declaration
       File "<phrase_10>", line 5, characters 2-29: Actual declaration
|}]
;;

(* 'c defaults to [value], 'a and 'b require that it's [value & value] *)
type ('a : value & value, 'b : value & value, 'c) tag =
  | Ok : ('a, 'b, 'a) tag
  | Error : ('a, 'b, 'b) tag
[%%expect.error {|
File "_", line 1, characters 9-25:
Error: Layout mismatch in final type declaration consistency check.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a is value
           because it instantiates an unannotated type parameter of tag,
           chosen to have layout value.
         But the layout of 'a must overlap with value & value
           because of the annotation on 'a in the declaration of the type tag.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]

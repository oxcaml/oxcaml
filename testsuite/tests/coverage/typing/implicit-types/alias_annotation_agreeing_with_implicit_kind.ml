(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/implicit-types/alias_annotation_agreeing_with_implicit_kind.ml
   (expect test): the items of it that reach code that no other test in stage 1
   reaches, converted to oxpect. *)

(* An alias [as ('a : k)], or a type parameter [('a : k)], whose annotation
   agrees with the implicit kind of ['a] has that kind, and errors give the
   annotation as the reason. *)

module M = struct
  [@@@implicit_kind: ('a : immediate)]
  type s = (string as ('a : immediate))
end
[%%expect.error {|
File "_", line 2, characters 23-25:
Error: This alias is bound to type string but is used as an instance of type
         ('a : immediate)
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the annotation on the type variable 'a.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

module M = struct
  [@@@implicit_kind: ('a : immediate)]
  type ('a : immediate) t = 'a list constraint 'a = string
end
[%%expect.error {|
File "_", line 2, characters 47-58:
Error: The type constraints are not consistent.
       Type ('a : immediate) is not compatible with type string
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the annotation on 'a in the declaration of the type t.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

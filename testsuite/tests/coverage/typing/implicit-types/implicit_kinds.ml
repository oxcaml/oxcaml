(* TEST
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/implicit-types/implicit_kinds.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Module structure attributes affect later declarations only. *)
module Structure_order = struct
  let before (x : 'before) = x
  let before_after_name (x : 'after) = x
  type 'box before_box
  type 'box before_later_box
  external before_ignore : 'ext -> unit = "%ignore"
  external before_later_ignore : 'ext -> unit = "%ignore"

  [@@@implicit_kind: ('after : bits64) * ('box : word) * ('ext : word)]

  let after (x : 'after) = [| x |]
  type 'box after_box
  external after_ignore : 'ext -> unit = "%ignore"
end
[%%expect.type {|
module Structure_order :
  sig
    val before : 'before -> 'before
    val before_after_name : 'after -> 'after
    type 'box before_box
    type 'box before_later_box
    external before_ignore : 'ext -> unit = "%ignore"
    external before_later_ignore : 'ext -> unit = "%ignore"
    val after : ('after : bits64). 'after -> 'after array
    type ('box : word) after_box
    external after_ignore : ('ext : word). 'ext -> unit = "%ignore"
  end
|}]

(* Signature implicit kinds do not affect an ascribed structure's environment. *)
module Sig_default_used_by_struct : sig
  [@@@implicit_kind: ('from_sig : bits64)]

  module type T = sig
    val pack : 'from_sig -> 'from_sig array
  end
end = struct
  module type T = module type of struct
    let pack (x : 'from_sig) = [| x |]
  end
end
[%%expect.error {|
File "_", lines 6-10, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module type T =
             sig
               val pack :
                 ('from_sig : value_maybe_null). 'from_sig -> 'from_sig array
                 @@ stateless
             end
         end
       is not included in
         sig
           module type T =
             sig
               val pack : ('from_sig : bits64). 'from_sig -> 'from_sig array
             end
         end
       Module type declarations do not match:
         module type T =
           sig
             val pack :
               ('from_sig : value_maybe_null). 'from_sig -> 'from_sig array
               @@ stateless
           end
       does not match
         module type T =
           sig
             val pack : ('from_sig : bits64). 'from_sig -> 'from_sig array
           end
       At position module type T = <here>
       Module types do not match:
         sig
           val pack :
             ('from_sig : value_maybe_null). 'from_sig -> 'from_sig array @@
             stateless
         end
       is not equal to
         sig
           val pack : ('from_sig : bits64). 'from_sig -> 'from_sig array
         end
       At position module type T = <here>
       Values do not match:
         val pack :
           ('from_sig : value_maybe_null). 'from_sig -> 'from_sig array @@
           stateless
       is not included in
         val pack : ('from_sig : bits64). 'from_sig -> 'from_sig array
       The type 'a -> 'a array is not compatible with the type 'b -> 'b array
       The layout of 'a is bits64
         because of the definition of pack at file "<phrase_1>", line 4, characters 4-43.
       But the layout of 'a must be a value layout
         because of the definition of pack at file "<phrase_1>", line 8, characters 13-38.
       File "<phrase_1>", line 4, characters 4-43: Expected declaration
       File "<phrase_1>", line 8, characters 8-12: Actual declaration
|}]

(* Quantification can't override the default. *)
module type S19 = sig
  [@@@implicit_kind: ('a : value mod immutable)]

  val j : ('a : value mod stateless) . 'b -> 'a
end
[%%expect.error {|
File "_", line 3, characters 12-13:
Error: The type variable 'a has conflicting kind annotations.
       It has an explicit annotation value mod stateless
       but was already implicitly annotated with value mod immutable
|}]

(* Implicit jkinds in [as] assignments. *)
module type S21 = sig
  [@@@implicit_kind: ('a : bits32)]

  val how : ([> `bad] as 'a) -> 'a
end
[%%expect.error {|
File "_", line 3, characters 26-27:
Error: This alias is bound to type [> `bad ]
       but is used as an instance of type ('a : bits32)
       The layout of [> `bad ] is value non_float
         because it's a polymorphic variant type.
       But the layout of [> `bad ] must be a sublayout of bits32
         because of the annotation on the implicit kind of type variables named a.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(* Quantification without annotations. *)
module type S25 = sig
  [@@@implicit_kind: ('w : word)]

  val f : 'w . 'w -> 'w
end
[%%expect.type {|
module type S25 = sig val f : ('w : word). 'w -> 'w end
|}]

(* Conflicting annotations in a type parameter to a type. *)
module type S36 = sig
  [@@@implicit_kind: ('a : word)]

  type ('a : value_or_null) t = 'a list
end
[%%expect.error {|
File "_", line 3, characters 8-26:
Error: The type variable 'a has conflicting kind annotations.
       It has an explicit annotation value_or_null
       but was already implicitly annotated with word
|}]

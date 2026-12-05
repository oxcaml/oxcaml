(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-layouts-or-null/existential_kind_annotations.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Kind annotations on existential type variables in patterns must not
   narrow the existential's declared kind. *)
type packed = Packed : ('a : value_or_null). 'a -> packed
[%%expect.type {|
type packed = Packed : 'a -> packed
|}]

(* Cannot falsely lower [value_or_null] to [value] *)
type packed = P : ('a : value_or_null). 'a -> packed
[%%expect.type {|
type packed = P : 'a -> packed
|}]

let f (P (type (a : value)) (x : a)) = ()
[%%expect.error {|
File "_", line 1, characters 20-25:
Error: The layout of a is value_or_null
         because of the definition of packed at file "<phrase_1>", line 1, characters 0-52.
       But the layout of a must be a sublayout of value
         because of the annotation on the existential variable a.
|}]

(* Omitting the kind annotation defaults to [value]. On a [value_or_null]
   constructor that is also unsound, and is rejected the same way. *)
let k (Packed (type a) (x : a)) = ()
[%%expect.error {|
File "_", line 1, characters 20-21:
Error: The layout of a is value_or_null
         because of the definition of packed at file "<phrase_0>", line 1, characters 0-57.
       But the layout of a must be a sublayout of value
         because it's an unannotated existential type variable.
|}]

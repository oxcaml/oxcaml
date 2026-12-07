(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Kind annotations on existential type variables in patterns must not
   narrow the existential's declared kind. *)

type packed = Packed : ('a : value_or_null). 'a -> packed

[%%expect.type {|
|}]

(* Matching the declared kind exactly is fine. *)

let h (Packed (type (a : value_or_null)) (x : a)) = ()

[%%expect.type {|
|}]

(* Cannot falsely lower [value_or_null] to [value] *)

type packed = P : ('a : value_or_null). 'a -> packed
[%%expect.error {|
Line 1, characters 0-52:
1 | type packed = P : ('a : value_or_null). 'a -> packed
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "packed/2" by "packed/3".
Line 1, characters 0-57:
1 | type packed = Packed : ('a : value_or_null). 'a -> packed
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "packed/2" came from this include.
Line 1, characters 4-5:
1 | let h (Packed (type (a : value_or_null)) (x : a)) = ()
        ^
  The value "h" has no valid type if "packed/2" is shadowed.
|}]

let f (P (type (a : value)) (x : a)) = ()
[%%expect.error {|
Line 1, characters 20-25:
1 | let f (P (type (a : value)) (x : a)) = ()
                        ^^^^^
Error: The layout of a is value_or_null
         because of the definition of packed at line 1, characters 0-52.
       But the layout of a must be a sublayout of value
         because of the annotation on the existential variable a.
|}]
[%%expect.type {|
|}]

(* Omitting the kind annotation defaults to [value]. On a [value_or_null]
   constructor that is also unsound, and is rejected the same way. *)

let k (Packed (type a) (x : a)) = ()

[%%expect.error {|
Line 1, characters 20-21:
1 | let k (Packed (type a) (x : a)) = ()
                        ^
Error: The layout of a is value_or_null
         because of the definition of packed at line 1, characters 0-57.
       But the layout of a must be a sublayout of value
         because it's an unannotated existential type variable.
|}]
[%%expect.type {|
|}]

(* Omitting the annotation is fine when the declared kind is [value]. *)

type packed_val = Packed_val : 'a. 'a -> packed_val

let m (Packed_val (type a) (x : a)) = ()

[%%expect.type {|
|}]

(* Cannot falsely lower [value] to [value non_pointer] *)

type packed = P : ('a : value). 'a -> packed

let f (P (type (a : value non_pointer)) (x : a)) = ()
[%%expect.error {|
Line 1, characters 20-37:
1 | let f (P (type (a : value non_pointer)) (x : a)) = ()
                        ^^^^^^^^^^^^^^^^^
Error: The layout of a is value
         because of the definition of packed at line 1, characters 0-44.
       But the layout of a must be a sublayout of value non_pointer
         because of the annotation on the existential variable a.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]

(* Cannot falsely lower along mode crossing:
   [value] to [value mod portable] *)

type packed = P : ('a : value). 'a -> packed

let f (P (type (a : value mod portable)) (x : a)) = ()
[%%expect.error {|
Line 1, characters 20-38:
1 | let f (P (type (a : value mod portable)) (x : a)) = ()
                        ^^^^^^^^^^^^^^^^^^
Error: The kind of a is value
         because of the definition of packed at line 1, characters 0-44.
       But the kind of a must be a subkind of value mod portable
         because of the annotation on the existential variable a.
|}]
[%%expect.type {|
|}]

(* Cannot falsely lower along a non-modal axis:
   [value] to [value mod external_] *)

type packed = P : ('a : value). 'a -> packed

let f (P (type (a : value mod external_)) (x : a)) = ()
[%%expect.error {|
Line 1, characters 20-39:
1 | let f (P (type (a : value mod external_)) (x : a)) = ()
                        ^^^^^^^^^^^^^^^^^^^
Error: The kind of a is value
         because of the definition of packed at line 1, characters 0-44.
       But the kind of a must be a subkind of value mod external_
         because of the annotation on the existential variable a.
|}]
[%%expect.type {|
|}]

(* Cannot falsely lower [any] to [float64] *)

type ('a : any) with_phantom
type with_phantom_packed =
  | P : ('a : any). 'a with_phantom -> with_phantom_packed

let f (P (type (a : float64)) (x : a with_phantom)) = ()
[%%expect.error {|
Line 1, characters 20-27:
1 | let f (P (type (a : float64)) (x : a with_phantom)) = ()
                        ^^^^^^^
Error: The layout of a is any
         because of the definition of with_phantom_packed at lines 1-2, characters 0-58.
       But the layout of a must be a sublayout of float64
         because of the annotation on the existential variable a.
|}]
[%%expect.type {|
|}]

(* Reverse direction *)

type packed = P : ('a : value). 'a -> packed

let f (P (type (a : value_or_null)) (x : a)) = ()
[%%expect.error {|
Line 1, characters 41-42:
1 | let f (P (type (a : value_or_null)) (x : a)) = ()
                                             ^
Error: This pattern matches values of type "a"
       but a pattern was expected which matches values of type "('a : value)"
       The layout of a is value_or_null
         because of the annotation on the existential variable a.
       But the layout of a must be a sublayout of value
         because of the definition of packed at line 1, characters 0-44.
|}]
[%%expect.type {|
|}]

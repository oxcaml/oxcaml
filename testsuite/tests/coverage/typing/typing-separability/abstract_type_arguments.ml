(* TEST
   flat-float-array;
   flags += " -w -53";
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-separability/abstract_type_arguments.ml, an expect test. *)

(* An abstract type might be defined as an unboxed type whose values are
   floats or not depending on its arguments, so the type variables in its
   arguments must be deeply separable, whatever type constructors they occur
   under. Existential variables are not, so unboxing them is rejected. *)

type 'a abs
[%%expect.type {|
type 'a abs
|}]
module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]

type 'a package = (module S with type t = 'a) abs
[%%expect.type {|
type 'a package = (module S with type t = 'a) abs
|}]
type e1 = E1 : 'a package -> e1 [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-43:
Error: This type cannot be unboxed because
       it might contain both float and non-float values,
       depending on the instantiation of the existential variable 'a.
       You should annotate it with [@@ocaml.boxed].
|}]


class ['a] c = object method m : 'a = assert false end
[%%expect.type {|
class ['a] c : object method m : 'a end
|}]
type ('a, 'r) class_type = ('a #c as 'r) abs
[%%expect.type {|
type ('a, 'r) class_type = 'r abs constraint 'r = 'a #c
|}]
type e2 = E2 : ('a, 'r) class_type -> e2 [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-52:
Error: This type cannot be unboxed because
       it might contain both float and non-float values,
       depending on the instantiation of an unnamed existential variable.
       You should annotate it with [@@ocaml.boxed].
|}]


type ('a, 'r) open_object = (< m : 'a; .. > as 'r) abs
[%%expect.type {|
type ('a, 'r) open_object = 'r abs constraint 'r = < m : 'a; .. >
|}]
type e3 = E3 : ('a, 'r) open_object -> e3 [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-53:
Error: This type cannot be unboxed because
       it might contain both float and non-float values,
       depending on the instantiation of an unnamed existential variable.
       You should annotate it with [@@ocaml.boxed].
|}]


type 'b poly_method = < m : 'a. 'a -> 'b > abs
[%%expect.type {|
type 'b poly_method = < m : 'a. 'a -> 'b > abs
|}]
type e4 = E4 : 'b poly_method -> e4 [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-47:
Error: This type cannot be unboxed because
       it might contain both float and non-float values,
       depending on the instantiation of the existential variable 'b.
       You should annotate it with [@@ocaml.boxed].
|}]


type 'a variant = [ `A | `B of 'a ] abs
[%%expect.type {|
type 'a variant = [ `A | `B of 'a ] abs
|}]
type e5 = E5 : 'a variant -> e5 [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-43:
Error: This type cannot be unboxed because
       it might contain both float and non-float values,
       depending on the instantiation of the existential variable 'a.
       You should annotate it with [@@ocaml.boxed].
|}]


(* Without type variables in the arguments, there is nothing to check. *)
type 'a closed_variant = [ `A | `B of int ] abs
[%%expect.type {|
type 'a closed_variant = [ `A | `B of int ] abs
|}]
type e6 = E6 : 'a closed_variant -> e6 [@@unboxed]
[%%expect.type {|
type e6 = E6 : 'a closed_variant -> e6 [@@unboxed]
|}]


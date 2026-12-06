(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/unequal_var_jkinds.ml, an expect test. *)

(* The existential variables of a constructor in a signature must have the
   same layouts as in the implementation. *)
module M : sig type t = A : ('a : value) . 'a -> t end =
  struct type t = A : ('a : immediate). 'a -> t end
[%%expect.error {|
File "_", line 1, characters 2-51:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A : ('a : immediate). 'a -> t end
       is not included in
         sig type t = A : 'a -> t end
       Type declarations do not match:
         type t = A : ('a : immediate). 'a -> t
       is not included in
         type t = A : 'a -> t
       Constructors do not match:
         A : ('a : immediate). 'a -> t
       is not the same as:
         A : 'a -> t
       The type ('a : immediate) is not equal to the type ('a0 : value)
       because the layouts of their variables are different.
       The layout of 'a is immediate
         because of the definition of t at file "<phrase_0>", line 1, characters 9-47.
       The layout of 'a0 is value
         because of the definition of t at file "<phrase_0>", line 1, characters 15-50.
       File "<phrase_0>", line 1, characters 15-50: Expected declaration
       File "<phrase_0>", line 1, characters 9-47: Actual declaration
|}]


module M : sig type t = A : ('a : immediate) . 'a -> t end =
  struct type t = A : ('a : value). 'a -> t end
[%%expect.error {|
File "_", line 1, characters 2-47:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A : 'a -> t end
       is not included in
         sig type t = A : ('a : immediate). 'a -> t end
       Type declarations do not match:
         type t = A : 'a -> t
       is not included in
         type t = A : ('a : immediate). 'a -> t
       Constructors do not match:
         A : 'a -> t
       is not the same as:
         A : ('a : immediate). 'a -> t
       The type ('a : value) is not equal to the type ('a0 : immediate)
       because the layouts of their variables are different.
       The layout of 'a is value
         because of the definition of t at file "<phrase_1>", line 1, characters 9-43.
       The layout of 'a0 is immediate
         because of the definition of t at file "<phrase_1>", line 1, characters 15-54.
       File "<phrase_1>", line 1, characters 15-54: Expected declaration
       File "<phrase_1>", line 1, characters 9-43: Actual declaration
|}]


module M : sig type 'b t = A : ('a : immediate) 'b. 'a * 'b -> 'b t end =
  struct type 'b t = A : ('a : value) 'b. 'a * 'b -> 'b t end
[%%expect.error {|
File "_", line 1, characters 2-61:
Error: Signature mismatch:
       Modules do not match:
         sig type 'b t = A : 'a * 'b -> 'b t end
       is not included in
         sig type 'b t = A : 'b ('a : immediate). 'a * 'b -> 'b t end
       Type declarations do not match:
         type 'b t = A : 'a * 'b -> 'b t
       is not included in
         type 'b t = A : 'b ('a : immediate). 'a * 'b -> 'b t
       Constructors do not match:
         A : 'a * 'b -> 'b t
       is not the same as:
         A : 'b ('a : immediate). 'a * 'b -> 'b t
       The type ('a : value) is not equal to the type ('a0 : immediate)
       because the layouts of their variables are different.
       The layout of 'a is value
         because of the definition of t at file "<phrase_2>", line 1, characters 9-57.
       The layout of 'a0 is immediate
         because of the definition of t at file "<phrase_2>", line 1, characters 15-67.
       File "<phrase_2>", line 1, characters 15-67: Expected declaration
       File "<phrase_2>", line 1, characters 9-57: Actual declaration
|}]


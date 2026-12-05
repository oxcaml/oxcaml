(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/with_constraint_errors.ml, an expect test. *)

(* Errors in [with type] constraints. *)

(* The constraints of the new definition must be consistent. *)
module type S = sig type 'a t end
[%%expect.type {|
module type S = sig type 'a t end
|}]
module type T = S with type 'a t = 'a constraint 'a = int constraint 'a = bool
[%%expect.error {|
File "_", line 1, characters 69-78:
Error: The type constraints are not consistent.
       Type int is not compatible with type bool
|}]


(* [private] is spurious when the original definition is not abstract, as
   its privacy is kept. *)
module type S = sig type t = private A end
[%%expect.type {|
module type S = sig type t = private A end
|}]
module N = struct type t = A end
[%%expect.type {|
module N : sig type t = A end
|}]
module type T = S with type t = private N.t
[%%expect.warn {|
File "_", line 1, characters 23-43:
Alert deprecated: spurious use of private
|}]
[%%expect.type {|
module type T = sig type t = N.t = private A end
|}]


(* The new definition can't have unbound type variables. *)
module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module type T = S with type t = private < m : 'a; .. >
[%%expect.error {|
File "_", line 1, characters 23-54:
Error: A type variable is unbound in this type declaration.
       In method m: 'a the variable 'a is unbound
|}]


(* Destructive substitutions only define type synonyms. *)
module type S = sig type t := private int end
[%%expect.error {|
File "_", line 1, characters 20-41:
Error: Only type synonyms are allowed on the right of :=
|}]


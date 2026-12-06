(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-private/with_private_row.ml, an expect test. *)

(* A [with] constraint can make a type a private row type. *)
module type S = sig type 'a t end
[%%expect.type {|
module type S = sig type 'a t end
|}]
module type T = S with type 'a t = private [< `A of 'a ]
[%%expect.type {|
module type T = sig type 'a t = private [< `A of 'a ] end
|}]


(* The first type of a recursive group can be constrained. *)
module type S = sig type t and u end
[%%expect.type {|
module type S = sig type t and u end
|}]
module type T = S with type t = private [< `A ]
[%%expect.type {|
module type T = sig type t = private [< `A ] and u end
|}]


(* The variance of the parameters of a private row type can be given in a
   type declaration... *)
type +'a t = private [< `A of 'a ]
[%%expect.type {|
type +'a t = private [< `A of 'a ]
|}]


(* CR-someday: ... but not in a [with] constraint, where the parameters of a
   private row type are always found to be invariant, whatever variance is
   given. *)
module type S = sig type 'a t end
[%%expect.type {|
module type S = sig type 'a t end
|}]
module type T = S with type +'a t = private [< `A of 'a ]
[%%expect.error {|
File "_", line 1, characters 23-57:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is invariant.
|}]


module type T = S with type -'a t = private [< `A of 'a -> unit ]
[%%expect.error {|
File "_", line 1, characters 23-65:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be contravariant,
       but it is invariant.
|}]


module type T = S with type +-'a t = private [< `A ]
[%%expect.error {|
File "_", line 1, characters 23-52:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be unrestricted,
       but it is invariant.
|}]


module type T = S with type !'a t = private [< `A of 'a ]
[%%expect.error {|
File "_", line 1, characters 23-57:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be injective,
       but it is noninjective.
|}]


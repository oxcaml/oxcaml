(* TEST
 flags = "-i-variance";
 oxpect;
*)

(* From testsuite/tests/typing-misc/injectivity.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Without the injectivity annotation, the cannot be defined *)
module N : sig type +'a t end = struct type 'a t = 'a list end
[%%expect.type {|
module N : sig type +'a t end
|}]

type 'a u = 'b constraint 'a = 'b N.t
[%%expect.error {|
File "_", line 1, characters 0-37:
Error: In the definition
         type !'a u = 'b constraint 'a = 'b N.t
       the type variable 'b cannot be deduced from the type parameters.
|}]

module M : sig type 'a t = private < m : int ; .. > end =
  struct type 'a t = < m : int ; n : 'a > end
[%%expect.type {|
module M : sig type 'a t = private < m : int; .. > end
|}]
type 'a u = M : 'a -> 'a M.t u
[%%expect.error {|
File "_", line 1, characters 0-30:
Error: In the GADT constructor
         M : 'a -> 'a M.t u
       the type variable 'a cannot be deduced from the type parameters.
|}]

module M : sig type !'a t = private < m : int ; .. > end =
  struct type 'a t = < m : int > end
[%%expect.error {|
File "_", line 1, characters 2-36:
Error: Signature mismatch:
       Modules do not match:
         sig type +-'a t = < m : int > end
       is not included in
         sig type !'a t = private < m : int; .. > end
       Type declarations do not match:
         type +-'a t = < m : int >
       is not included in
         type !'a t
       Their variances do not agree.
       File "<phrase_4>", line 1, characters 15-52: Expected declaration
       File "<phrase_4>", line 1, characters 9-32: Actual declaration
|}]

(* Beware of constrained parameters *)
type (_,_) eq = Refl : ('a,'a) eq
[%%expect.type {|
type (!_, !_) eq = Refl : ('a, 'a) eq
|}]
type !'a t = private 'b constraint 'a = < b : 'b >
[%%expect.type {|
type !'a t = private 'b constraint 'a = < b : 'b >
|}]

type !'a t = private 'b constraint 'a = < b : 'b; c : 'c >
[%%expect.error {|
File "_", line 1, characters 0-58:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be injective,
       but it is noninjective.
|}]
module M : sig type !'a t constraint 'a = < b : 'b; c : 'c > end =
  struct type nonrec 'a t = 'a t end
[%%expect.error {|
File "_", line 1, characters 2-36:
Error: Signature mismatch:
       Modules do not match:
         sig type nonrec !'a t = 'a t constraint 'a = < b : 'b > end
       is not included in
         sig type !'a t constraint 'a = < b : 'b; c : 'c > end
       Type declarations do not match:
         type !'a t = 'a t constraint 'a = < b : 'b >
       is not included in
         type !'a t constraint 'a = < b : 'b; c : 'c >
       Their parameters differ:
       The type < b : 'a > is not equal to the type < b : 'b; c : 'c >
       The first object type has no method c
       File "<phrase_8>", line 1, characters 15-60: Expected declaration
       File "<phrase_8>", line 1, characters 9-32: Actual declaration
|}]
let inj_t : type a b. (<b:_; c:a> M.t, <b:_; c:b> M.t) eq -> (a, b) eq =
  fun Refl -> Refl
[%%expect.error {|
File "_", line 1, characters 6-10:
Error: This pattern matches values of type
         (< b : $0; c : a > M.t, < b : $0; c : a > M.t) eq
       but a pattern was expected which matches values of type
         (< b : $0; c : a > M.t, < b : 'a; c : b > M.t) eq
       Type < b : $0; c : a > M.t is not compatible with type
         < b : 'a; c : b > M.t
       The type constructor $0 would escape its scope
|}]

(* Try to be clever *)
type 'a t = unit
[%%expect.type {|
type +-'a t = unit
|}]
type !'a u = int constraint 'a = 'b t
[%%expect.type {|
type !'a u = int constraint 'a = 'b t
|}]

(* Break it (using magic) *)
module Vec : sig
  type +!'a t
  val eqt : ('a t, 'b t) eq
end = struct
  type 'a t = 'a
  let eqt = Obj.magic Refl (* Never do that! *)
end
[%%expect.type {|
module Vec : sig type +!'a t val eqt : ('a t, 'b t) eq end
|}]

type _ ty =
  | Int : int ty
  | Vec : 'a ty -> 'a Vec.t ty
[%%expect.type {|
type !_ ty = Int : int ty | Vec : 'a ty -> 'a Vec.t ty
|}]

let coe : type a b. (a,b) eq -> a ty -> b ty =
  fun Refl x -> x
[%%expect.type {|
val coe : ('a, 'b) eq -> 'a ty -> 'b ty
|}]
let eq_int_any : type a.  unit -> (int, a) eq = fun () ->
  let vec_ty : a Vec.t ty = coe Vec.eqt (Vec Int) in
  let Vec Int = vec_ty in Refl
[%%expect.warn {|
File "_", line 2, characters 2-30:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Vec (Vec Int)
|}]
[%%expect.type {|
val eq_int_any : unit -> (int, 'a) eq
|}]

type 'a t = 'b constraint 'a = <b : 'b; c : 'c>
[%%expect.type {|
type 'a t = 'b constraint 'a = < b : 'b; c : 'c >
|}]
type _ u = M : 'a -> 'a t u
[%%expect.error {|
File "_", line 1, characters 0-27:
Error: In the GADT constructor
         M : < b : 'a; c : 'b > -> < b : 'a; c : 'b > t u
       the type variable 'b cannot be deduced from the type parameters.
|}]

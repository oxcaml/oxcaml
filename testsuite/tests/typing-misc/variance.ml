(* TEST
 flags = "-i-variance";
 oxpect;
*)

(* Syntax *)
type +'a t;;
type -'a t;;
type +-'a t;;
type -+'a t;;
type + 'a t;;
type - 'a t;;
type +- 'a t;;
type -+ 'a t;;
[%%expect.type {|
|}]
(* Expect doesn't support syntax errors
type + - 'a t
[%%expect]
*)

(* #8698 *)

(* Actually, this is not a bug *)
type +'a t = [> `Foo of 'a -> unit] as 'a;;
[%%expect.type {|
|}]

(* strengthening *)

type 'a t = (('a -> unit) -> unit);;
let tl = !(ref ([] : 'a t list));;
[%%expect.error {|
File "_", line 1, characters 4-6:
Error: The type of this expression, (('_a -> unit) -> unit) list,
       contains the non-generalizable type variable(s): '_a.
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}]

type 'a u = U of (('a -> unit) -> unit);;
let ul = !(ref ([] : 'a u list));;
[%%expect.type {|
|}]

(* #11869 *)

module type s = sig type t end;;
type !'a t = (module s with type t = 'a);;
[%%expect.type {|
|}]

(* Composition *)
type -'a n
type +'a p
type !'a i

type +'a error_np = 'a n p;;
[%%expect.error {|
File "_", line 1, characters 0-26:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is contravariant.
|}]
[%%expect.type {|
|}]


type +'a error_pn = 'a p n;;
[%%expect.error {|
File "_", line 1, characters 0-26:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is contravariant.
|}]
[%%expect.type {|
|}]

type -'a error_pp = 'a p p;;
[%%expect.error {|
File "_", line 1, characters 0-26:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be contravariant,
       but it is covariant.
|}]
[%%expect.type {|
|}]

type -'a error_nn = 'a n n;;
[%%expect.error {|
File "_", line 1, characters 0-26:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be contravariant,
       but it is covariant.
|}]
[%%expect.type {|
|}]

type !'a inj_in = 'a i n
[%%expect.error {|
File "_", line 1, characters 0-24:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be injective,
       but it is noninjective.
|}]
[%%expect.type {|
|}]

type !'a inj_in = 'a n i
[%%expect.error {|
File "_", line 1, characters 0-24:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be injective,
       but it is noninjective.
|}]
[%%expect.type {|
|}]

module Make_covariant(M: sig type 'a t end): sig
  type 'a i = 'a
  type +'a t = 'a i M.t
end = struct
  type 'a i = 'a
  type +'a t = 'a i M.t
end
[%%expect.error {|
File "_", line 5, characters 2-23:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is invariant.
|}]

module Positive_ref = Make_covariant(struct type 'a t = 'a ref end)
[%%expect.error {|
File "_", line 1, characters 22-36:
Error: Unbound module Make_covariant
|}]
[%%expect.type {|
|}]


(* #14200 *)

module M : sig
  type 'a t = private string
  type foo = private int
  type bar = private int
  val foo : foo t
end = struct
  type 'a t = string
  type foo = private int
  type bar = private int
  let foo = "foo"
end;;
[%%expect.type {|
|}]

module Coerce : sig
  type +'a pos = private string
  type -'a neg = private string

  val p : 'a M.t -> 'a pos
  val pn : 'a pos -> 'a neg
  val n : 'a neg -> 'a M.t
end = struct
  type 'a pos = 'a M.t
  type 'a neg = 'a M.t

  let p = Fun.id
  let pn = Fun.id
  let n = Fun.id
end
[%%expect.error {|
File "_", lines 7-14, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type 'a pos = 'a M.t
           type 'a neg = 'a M.t
           val p : 'a -> 'a
           val pn : 'a -> 'a
           val n : 'a -> 'a
         end
       is not included in
         sig
           type +'a pos = private string
           type -'a neg = private string
           val p : 'a M.t -> 'a pos
           val pn : 'a pos -> 'a neg
           val n : 'a neg -> 'a M.t
         end
       Type declarations do not match:
         type 'a pos = 'a M.t
       is not included in
         type +'a pos = private string
       Their variances do not agree.
       File "<phrase_27>", line 1, characters 2-31: Expected declaration
       File "<phrase_27>", line 8, characters 2-22: Actual declaration
|}]

let bar : M.bar M.t =
  M.foo
  |> Coerce.p
  |> (fun t -> (t :> int Coerce.pos))
  |> Coerce.pn
  |> (fun t -> (t :> M.bar Coerce.neg))
  |> Coerce.n ;;
[%%expect.error {|
File "_", line 6, characters 5-11:
Error: Unbound module Coerce
|}]
[%%expect.type {|
|}]

type 'a priv = private int

module Bad : sig
  type +-'a t = private int
  val inj : 'a priv -> 'a t
  val prj : 'a t -> 'a priv
end = struct
  type 'a t = 'a priv
  let inj = Fun.id
  let prj = Fun.id
end
[%%expect.error {|
File "_", lines 4-8, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a priv val inj : 'a -> 'a val prj : 'a -> 'a end
       is not included in
         sig
           type +-'a t = private int
           val inj : 'a priv -> 'a t
           val prj : 'a t -> 'a priv
         end
       Type declarations do not match:
         type 'a t = 'a priv
       is not included in
         type +-'a t = private int
       Their variances do not agree.
       File "<phrase_30>", line 1, characters 2-27: Expected declaration
       File "<phrase_30>", line 5, characters 2-21: Actual declaration
|}]
let cast x = x |> Bad.inj |> (fun x -> (x :> _ M.t)) |> Bad.prj;;
[%%expect.error {|
File "_", line 1, characters 56-59:
Error: Unbound module Bad
|}]
[%%expect.type {|
|}]

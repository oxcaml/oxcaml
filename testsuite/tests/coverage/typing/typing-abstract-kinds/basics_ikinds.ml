(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-abstract-kinds/basics_ikinds.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(***********************************************************)
(* Test: Abstract kinds are no concrete kind in particular *)
kind_ k

type t : k = #(float# * int64_u)
[%%expect.error {|
File "_", line 1, characters 0-32:
Error: The kind of type #(float# * int64_u) is 
           float64 mod everything & bits64 mod everything
         because it is an unboxed tuple.
       But the kind of type #(float# * int64_u) must be a subkind of k
         because of the definition of t at file "<phrase_1>", line 1, characters 0-32.
|}]

(**********************************************)
(* Test: Abstract kinds are not representable *)
kind_ k

type t : k

let f (x : t) = x
[%%expect.error {|
File "_", line 1, characters 6-13:
Error: This pattern matches values of type t
       but a pattern was expected which matches values of type
         ('a : '_representable_layout_1)
       The kind of t is k
         because of the definition of t at file "<phrase_3>", line 1, characters 0-10.
       But the kind of t must be representable
         because we must know concretely how to pass a function argument.
|}]

type s3 : any mod contended = t
[%%expect.error {|
File "_", line 1, characters 0-31:
Error: The kind of type t is k
         because of the definition of t at file "<phrase_3>", line 1, characters 0-10.
       But the kind of type t must be a subkind of any mod contended
         because of the definition of s3 at file "<phrase_5>", line 1, characters 0-31.
|}]

(************************)
(* Test: no with bounds *)
type t

kind_ k = immutable_data with t
[%%expect.error {|
File "_", line 1, characters 30-31:
Error: 'with' syntax is not allowed in kind declarations.
|}]

(***************************************)
(* Test: you can shadow built-in kinds *)
module Spicy = struct
  kind_ value = float64 & float64

  type t : value = #(float# * float#)
end

(***********************************)
(* Test: Abstracting in signatures *)

(* You can abstract away an alias *)
module M : sig
  kind_ k

  type t : k

  val f : unit -> t
end = struct
  kind_ k = value

  type t = string

  let f () = "hi mom"
end

(* But be careful - now we don't know enough to call f! *)
let _ = M.f ()
[%%expect.error {|
File "_", line 1, characters 8-14:
Error: This expression has type M.t but an expression was expected of type
         ('a : '_representable_layout_2)
       The kind of M.t is M.k
         because of the definition of t at file "<phrase_9>", line 3, characters 2-12.
       But the kind of M.t must be representable
         because it's the type of a variable bound by a `let`.
|}]

module M : sig
  kind_ k = value
end = struct
  kind_ k
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig kind_ k end
       is not included in
         sig kind_ k = value end
       Kind declarations do not match:
         kind_ k
       is not included in
         kind_ k = value
       The the first is abstract, but the second is not.
       File "<phrase_11>", line 1, characters 2-17: Expected declaration
       File "<phrase_11>", line 3, characters 2-9: Actual declaration
|}]

(* A kind alias to a non-cyclic kind within the same recursive group
   is fine. *)
module rec M : sig
  kind_ k = value
end = struct
  kind_ k = value
end
and N : sig
  kind_ j = M.k
end = struct
  kind_ j = M.k
end

(* A longer kind cycle. *)
module rec A : sig
  kind_ ka = D.kd
end = struct
  kind_ ka = D.kd
end
and B : sig
  kind_ kb = A.ka mod global
end = struct
  kind_ kb = A.ka mod global
end
and C : sig
  kind_ kc = B.kb
end = struct
  kind_ kc = B.kb
end
and D : sig
  kind_ kd = C.kc mod contended many
end = struct
  kind_ kd = C.kc mod contended many
end
[%%expect.error {|
File "_", lines 1-4, characters 0-3:
Error: The kind A.ka is cyclic:
         A.ka = D.kd,
         D.kd = C.kc mod many contended,
         C.kc mod many contended contains C.kc,
         C.kc = B.kb,
         B.kb = A.ka mod global,
         A.ka mod global contains A.ka
|}]

(* Kind declarations that come from signatures which are defined before the
   recursive group are fine, since they can't be use to introduce recursive
   kinds. *)
module K : sig
  kind_ k
end = struct
  kind_ k
end

module rec M : sig
  module M1 = K
  module M2 : module type of K
end = struct
  module M1 = K
  module M2 = K
end

(*********************************)
(* Test: arrays and separability *)

(* Since fully abstract kinds aren't separable, you can't have an array of
   them. But you can have an array of a kind with abstract base and the
   appropriate mod bound. *)
kind_ k
type t1 : k
type s1 = t1 array
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: This type t1 should be an instance of type ('a : any separable)
       The kind of t1 is k
         because of the definition of t1 at file "<phrase_17>", line 1, characters 0-11.
       But the kind of t1 must be a subkind of any separable
         because it's the type argument to the array type.
|}]

(******************************)
(* Test: Bad product behavior *)

(* We reject this for now. See internal ticket 5769. *)
kind_ k
kind_ k_prod = k & k
[%%expect.error {|
File "_", line 1, characters 15-20:
Error: Abstract kinds are not yet supported in products.
|}]

(************************************)
(* Test: include functor and nondep *)

(* By testing include functor, this also tests [sig_make_manifest] and
   [nondep_*] for jkinds. Note the functor parameter appears in a kind
   in three key positions handled separately by nondep:
   - kind decl manifest
   - type decl kind annotation
   - type decl parameter
   And this test checks that after the functor application, the typechecker can
   see the relationship between the result and the "parameter". *)
module type S = sig
  kind_ k1
  type t1 : k1
end

module F(X : S) = struct
  kind_ k2 = X.k1
  type ('a : X.k1) t1' : X.k1
end

kind_ k1
type t1 : k1

include functor F
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: Signature mismatch in included functor's parameter:
       The kind k1 is required but not provided
       File "<phrase_21>", line 1, characters 2-10: Expected declaration
       The type t1 is required but not provided
       File "<phrase_21>", line 2, characters 2-14: Expected declaration
|}]

type ('a : k2) s
[%%expect.error {|
File "_", line 1, characters 11-13:
Error: Unbound kind k2
|}]
type r = t1 s
[%%expect.error {|
File "_", line 1, characters 12-13:
Error: Unbound type constructor s
|}]
type t2 : k2
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: Unbound kind k2
|}]
type q : k2 = t2 t1'
[%%expect.error {|
File "_", line 1, characters 9-11:
Error: Unbound kind k2
|}]

(****************************)
(* Test: Nondep error cases *)

(* We can't always round up jkinds with abstract bases, so we may need to error
   because of a type that can't be erased in the with bounds. *)
module F(X : sig type t end) = struct
  kind_ k
  type t : k with X.t
end

module M = F(struct type t end)
[%%expect.error {|
File "_", line 1, characters 11-31:
Error: This functor has type
       functor (X : sig type t end) -> sig kind_ k type t : k with X.t end
       The parameter cannot be eliminated in the result type.
       Please bind the argument to a module identifier.
|}]

include struct
  open struct
    kind_ k
  end
  kind_ k' = k
end
[%%expect.error {|
File "_", lines 1-3, characters 2-5:
Error: The kind k introduced by this open appears in the signature.
File "_", line 4, characters 2-14:
  The kind k' has no valid definition if k is hidden.
|}]

(* Illegal shadowing (similar to first test in [typing-sigsubst/sigsubst.ml]) *)
module type S1 = sig
  kind_ k
  type t1 : k
end
module type S2 = sig
  kind_ k
  type t2 : k
end
module type Combined = sig
  include S1
  include S2
end
[%%expect.error {|
File "_", line 2, characters 2-12:
Error: Illegal shadowing of included kind k/2 by k/1.
File "_", line 1, characters 2-12:
  Kind k/2 came from this include.
File "_", line 2, characters 2-13:
  The type t1 has no valid kind if k/2 is shadowed.
|}]

(*****************************************************)
(* Test: Kinds in generative vs applicative functors *)

(* This is an applicative functor - we check that [F(X).k] gives the same [k]
   for the same [X] (and different [k]s for different [X]s. *)
module F (X : sig type t end) = struct
  kind_ k
end

module M1 = struct type t end
module M2 = struct type t end

module F_M1 = F(M1)
module F_M1' = F(M1)
module F_M2 = F(M2)

module M : sig kind_ k = F_M1.k end = F_M1'
module M : sig kind_ k = F_M1'.k end = F_M1

module M : sig kind_ k = F_M2.k end = F_M1
[%%expect.error {|
File "_", line 1, characters 38-42:
Error: Signature mismatch:
       Modules do not match:
         sig kind_ k = F(M1).k end
       is not included in
         sig kind_ k = F_M2.k end
       Kind declarations do not match:
         kind_ k = F(M1).k
       is not included in
         kind_ k = F_M2.k
       Their definitions are not equal.
       File "<phrase_44>", line 1, characters 15-31: Expected declaration
       File "<phrase_36>", line 1, characters 2-9: Actual declaration
File "<phrase_34>", line 1, characters 2-9:
  Definition of kind k/1
File "<phrase_33>", line 1, characters 2-9:
  Definition of kind k/2
|}]

module F_gen (X : sig type s end) () = struct kind_ k end

module F_app (X : sig type s end) = struct
  include X
  include functor F_gen
end
[%%expect.error {|
File "_", line 2, characters 18-23:
Error: This functor creates fresh kinds when applied.
       Including it is not allowed inside applicative functors.
|}]

(* Nor an include functor. *)
module F(X : sig kind_ k end) = X
[%%expect.error {|
File "_", line 1, characters 0-33:
Error: Illegal shadowing of included module F/2 by F/3.
File "_", lines 1-2, characters 0-3:
  Module F/2 came from this include.
File "_", line 1, characters 0-19:
  The module F_M1 has no valid type if F/2 is shadowed.
|}]

module M = struct
  kind_ k

  include functor F
end
[%%expect.error {|
File "_", line 3, characters 2-19:
Error: Multiple definition of the kind name k.
       Names must be unique in a given structure or signature.
|}]

(***********************************)
(* Test: With kinds and subkinding *)
kind_ k1
kind_ k2
type t1 : k1
type t2 : k2
type ('a : k1) require_k1

(* should be rejected *)
type a : k2 with t1 with t2
type b = a require_k1
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: This type a should be an instance of type ('a : k1)
       The kind of a is k2 with t1 with t2
         because of the definition of a at file "<phrase_54>", line 1, characters 0-27.
       But the kind of a must be a subkind of k1
         because of the definition of require_k1 at file "<phrase_53>", line 1, characters 0-25.
|}]

(* Propagation against an abstract kind infers constant bounds, while
   preserving arguments already bounded by that kind. *)
type ('a : any) with_k1 : k1 with 'a

type 'a inferred = 'a with_k1 require_k1

(*******************************************)
(* Test: Regression test for bug in nondep *)

(* Multiple applications of a functor whose result mentions the parameter's
   abstract kind shouldn't affect each other. *)
type ('a : any) id : value

module F (X : sig kind_ ka end) : sig
  val mk : ('a : X.ka). 'a id -> 'a id
end = struct
  let mk x = x
end

module _ = F (struct kind_ ka = value_or_null end)
module M = F (struct kind_ ka = any end)

(************************************************************)
(* Test: Sharing a mutable cell across functor applications *)
let cell = ref (None : (_ : any) id option)

(* When G is applied to an anonymous argument, nondep will copy the weak type
   variable in its output, but this test confirms that the subsequent inclusion
   check unifies it back with the original. *)
module G (X : sig kind_ ka end) = struct
  let c = (cell : (_ : X.ka) id option ref)
end
[%%expect.error {|
File "_", line 1, characters 11-15:
Error: The value cell has type 'a id option ref
       but an expression was expected of type 'b id option ref
       The kind constructor X.ka would escape its scope
|}]

(*******************************************************************)
(* Test: A kind that escapes its scope is replaced by its expansion *)
let cell_manifest = ref (None : (_ : any) id option)

module G_manifest (X : sig end) = struct
  kind_ k = immediate
  let c = (cell_manifest : (_ : k) id option ref)
end

let f_refine (x : (_ : any) id option ref) =
  let module G (X : sig kind_ ka end) = struct
    let () = x := (None : (_ : X.ka) id option)
  end in
  ()
[%%expect.error {|
File "_", line 2, characters 18-47:
Error: This expression has type 'a id option
       but an expression was expected of type 'b id option
       The kind of 'a is any
         because of the annotation on the wildcard _ at file "<phrase_66>", line 1, characters 18-27.
       But the kind of 'a must be a subkind of X.ka
         because of the annotation on the wildcard _ at file "<phrase_66>", line 2, characters 26-36.
       The kind constructor X.ka would escape its scope.
|}]

(*************************************************************************)
(* Test: Non-generalizable variables in the type of a module can't have its
   local kinds *)
let x_letmodule =
  let module M = struct
    kind_ k
    let r = ref (None : (_ : k) id option)
  end in
  M.r
[%%expect.error {|
File "_", lines 1-5, characters 2-5:
Error: The type of this module,
       sig kind_ k val r : '_weak1 id option ref end,
       contains a non-generalized variable '_weak1 of kind k.
       The kind constructor k would escape its scope.
|}]

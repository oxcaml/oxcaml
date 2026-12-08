(* TEST
   flags = "-no-ikinds";
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* Basic tests for abstract kinds. [with kind_] substitutions are tested in
   [with_constraints.ml]. *)

(****************************************************)
(* Test: Abstract kinds allowed in sigs and structs *)

kind_ k

module type S = sig
  kind_ k
  type t : k
end

module M = struct
  kind_ k
  type t : k
end

module M' : S = M
[%%expect.type {|
kind_ k
module type S = sig kind_ k type t : k end
module M : sig kind_ k type t : k end
module M' : S
|}]

(**************************************************)
(* Test: Kind aliases allowed in sigs and structs *)

kind_ k = immutable_data

module type S = sig
  kind_ k = float64
  type t : k
end

module M = struct
  kind_ k = float64
  type t : k
end

module M' : S = M
[%%expect.type {|
kind_ k = immutable_data
module type S = sig kind_ k = float64 type t : float64 end
module M : sig kind_ k = float64 type t : float64 end
module M' : S
|}]

(***********************************************************)
(* Test: Abstract kinds are no concrete kind in particular *)

kind_ k
[%%expect.type {|
kind_ k
|}]

type t : k = int
[%%expect.error {|
Line 1, characters 0-16:
1 | type t : k = int
    ^^^^^^^^^^^^^^^^
Error: The kind of type "int" is immediate
         because it is the primitive type int.
       But the kind of type "int" must be a subkind of k
         because of the definition of t at line 1, characters 0-16.
|}]

type t : k = float#
[%%expect.error {|
Line 1, characters 0-19:
1 | type t : k = float#
    ^^^^^^^^^^^^^^^^^^^
Error: The kind of type "float#" is float64 mod everything
         because it is the unboxed version of the primitive type float.
       But the kind of type "float#" must be a subkind of k
         because of the definition of t at line 1, characters 0-19.
|}]

type t : k = int64_u
[%%expect.error {|
Line 1, characters 0-20:
1 | type t : k = int64_u
    ^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "int64_u" is bits64 mod everything
         because it is the primitive type int64_u.
       But the kind of type "int64_u" must be a subkind of k
         because of the definition of t at line 1, characters 0-20.
|}]

type t : k = #(float# * int64_u)
[%%expect.error {|
Line 1, characters 0-32:
1 | type t : k = #(float# * int64_u)
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "#(float# * int64_u)" is
           float64 mod everything & bits64 mod everything
         because it is an unboxed tuple.
       But the kind of type "#(float# * int64_u)" must be a subkind of k
         because of the definition of t at line 1, characters 0-32.
|}]

(**********************************************)
(* Test: Abstract kinds are not representable *)

kind_ k

type t : k

let f (x : t) = x
[%%expect.error {|
Line 5, characters 6-13:
5 | let f (x : t) = x
          ^^^^^^^
Error: This pattern matches values of type "t"
       but a pattern was expected which matches values of type
         "('a : '_representable_layout_1)"
       The kind of t is k
         because of the definition of t at line 3, characters 0-10.
       But the kind of t must be representable
         because we must know concretely how to pass a function argument.
|}]
[%%expect.type {|
kind_ k
type t : k
|}]

let _ = let x : ('a : k) = assert false in ()
[%%expect.error {|
Line 1, characters 12-13:
1 | let _ = let x : ('a : k) = assert false in ()
                ^
Error: This pattern matches values of type "('a : k)"
       but a pattern was expected which matches values of type
         "('b : '_representable_layout_2)"
       The layout of 'a is '_representable_layout_2
         because it's the type of a variable bound by a `let`.
       But the layout of 'a must overlap with the abstract kind k
         because of the annotation on the type variable 'a.
|}]

(*********************************************)
(* Test: Abstract kinds are a subkind of max *)

kind_ k
type t : k

type s : any = t
[%%expect.type {|
kind_ k
type t : k
type s = t
|}]

type s : bits32 = t
[%%expect.error {|
Line 1, characters 0-19:
1 | type s : bits32 = t
    ^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is k
         because of the definition of t at line 2, characters 0-10.
       But the kind of type "t" must be a subkind of bits32
         because of the definition of s at line 1, characters 0-19.
|}]

kind_ k_portable = k mod portable

type t_portable : k_portable
type s_portable : any mod portable = t_portable
[%%expect.type {|
kind_ k_portable = k mod portable
type t_portable : k mod portable
type s_portable = t_portable
|}]

(****************************************************)
(* Test: kind aliases work like the kind they alias *)

kind_ k = value & value mod portable

type t : k

type s1 : value & value = t
type s2 : value & value mod portable = t
type s3 : any mod portable = t
type s4 : any = t

let require_portable (_x : t @ portable) = ()
let cross_portable : t -> unit = fun x -> require_portable x
[%%expect.type {|
kind_ k = value mod portable & value mod portable
type t : value mod portable & value mod portable
type s1 = t
type s2 = t
type s3 = t
type s4 = t
val require_portable : t @ portable -> unit
val cross_portable : t -> unit
|}]

type s5 : value & value mod global = t
[%%expect.error {|
Line 1, characters 0-38:
1 | type s5 : value & value mod global = t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value mod portable & value mod portable
         because of the definition of t at line 3, characters 0-10.
       But the kind of type "t" must be a subkind of
           value mod global & value mod global
         because of the definition of s5 at line 1, characters 0-38.
|}]

let does_not_cross_local (x : t @ local) : t @ global = x
[%%expect.error {|
Line 1, characters 56-57:
1 | let does_not_cross_local (x : t @ local) : t @ global = x
                                                            ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

(****************************************************************)
(* Test: expanding through aliases takes the meet of the bounds *)

module A = struct
  kind_ ka = float64
end

module B = struct
  kind_ kb = A.ka mod portable
end

module C = struct
  kind_ kc = B.kb
end

module D = struct
  kind_ kd = C.kc mod global
end

type t : D.kd

type s1 : float64 mod portable global = t
type s2 : any mod portable global = t
[%%expect.type {|
module A : sig kind_ ka = float64 end
module B : sig kind_ kb = float64 mod portable end
module C : sig kind_ kc = float64 mod portable end
module D : sig kind_ kd = float64 mod global portable end
type t : float64 mod global portable
type s1 = t
type s2 = t
|}]

type s3 : any mod contended = t
[%%expect.error {|
Line 1, characters 0-31:
1 | type s3 : any mod contended = t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is float64 mod global portable
         because of the definition of t at line 17, characters 0-13.
       But the kind of type "t" must be a subkind of any mod contended
         because of the definition of s3 at line 1, characters 0-31.
|}]

(************************)
(* Test: no with bounds *)

type t

kind_ k = immutable_data with t
[%%expect.error {|
Line 3, characters 30-31:
3 | kind_ k = immutable_data with t
                                  ^
Error: 'with' syntax is not allowed in kind declarations.
|}]
[%%expect.type {|
type t
|}]

(* This one could be allowed because the concrete with bound could be expanded
   away, but for simplicity we choose not to. *)
kind_ k = immutable_data with int
[%%expect.error {|
Line 1, characters 30-33:
1 | kind_ k = immutable_data with int
                                  ^^^
Error: 'with' syntax is not allowed in kind declarations.
|}]

(**********************)
(* Test: no recursion *)

kind_ k_rec = k_rec
[%%expect.error {|
Line 1, characters 14-19:
1 | kind_ k_rec = k_rec
                  ^^^^^
Error: Unbound kind "k_rec"
|}]

(***************************************)
(* Test: you can shadow built-in kinds *)

module Spicy = struct
  kind_ value = float64 & float64

  type t : value = #(float# * float#)
end
[%%expect.type {|
module Spicy :
  sig kind_ value = float64 & float64 type t = #(float# * float#) end
|}]

type t : Spicy.value = string
[%%expect.error {|
Line 1, characters 0-29:
1 | type t : Spicy.value = string
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "string" is value non_float
         because it is the primitive type string.
       But the layout of type "string" must be a sublayout of float64 & float64
         because of the definition of t at line 1, characters 0-29.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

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
[%%expect.type {|
module M : sig kind_ k type t : k val f : unit -> t end
|}]

(* But be careful - now we don't know enough to call f! *)
let _ = M.f ()
[%%expect.error {|
Line 1, characters 8-14:
1 | let _ = M.f ()
            ^^^^^^
Error: This expression has type "M.t" but an expression was expected of type
         "('a : '_representable_layout_3)"
       The kind of M.t is M.k
         because of the definition of t at line 4, characters 2-12.
       But the kind of M.t must be representable
         because it's the type of a variable bound by a `let`.
|}]

(* If you expose the definition, you have to be exact. *)
module M : sig
  kind_ k = value
end = struct
  kind_ k = immediate
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   kind_ k = immediate
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig kind_ k = immediate end
       is not included in
         sig kind_ k = value end
       Kind declarations do not match:
         kind_ k = immediate
       is not included in
         kind_ k = value
       Their definitions are not equal.
|}]

module M : sig
  kind_ k = immediate
end = struct
  kind_ k = value
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   kind_ k = value
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig kind_ k = value end
       is not included in
         sig kind_ k = immediate end
       Kind declarations do not match:
         kind_ k = value
       is not included in
         kind_ k = immediate
       Their definitions are not equal.
|}]

module M : sig
  kind_ k = value
end = struct
  kind_ k
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   kind_ k
5 | end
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
|}]

module M : sig
  kind_ k = any
end = struct
  kind_ k
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   kind_ k
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig kind_ k end
       is not included in
         sig kind_ k = any end
       Kind declarations do not match:
         kind_ k
       is not included in
         kind_ k = any
       The the first is abstract, but the second is not.
|}]

(*********************************)
(* Test: Recursive module basics *)

(* Kind declarations are supported in recursive module signatures. *)
module rec M : sig
  kind_ k
end = struct
  kind_ k
end
[%%expect.type {|
module rec M : sig kind_ k end
|}]

(* And in recursive structures. *)
module rec M : sig
  type t : value
end = struct
  kind_ k = value
  type t : k
end
[%%expect.type {|
module rec M : sig type t end
|}]

(* Kind declarations also work in nested modules and functors *)
module rec M : sig
  module N : sig
    kind_ k
  end
end = struct
  module N = struct
    kind_ k
  end
end
[%%expect.type {|
module rec M : sig module N : sig kind_ k end end
|}]

module rec M : sig
  module F (Arg : sig end) : sig
    kind_ k
  end
end = struct
  module F (Arg : sig end) = struct
    kind_ k
  end
end
[%%expect.type {|
module rec M : sig module F : functor (Arg : sig end) -> sig kind_ k end end
|}]

(* Kind alias is preserved in a recursive module. *)
module rec M : sig
  kind_ k = value
end = struct
  kind_ k = value
end
[%%expect.type {|
module rec M : sig kind_ k = value end
|}]

(* Limitation: kind declaration manifests are erased during recursive module
   type approximation, so you can't depend on the RHS of a kind alias within a
   recursive group. *)
module rec M : sig
  kind_ k = value
  type s : k
end = struct
  kind_ k = value
  type s = int
end
and N : sig
  type ('a : value) t
  type r = M.s t
end = struct
  type 'a t = 'a list
  type r = M.s t
end
[%%expect.error {|
Line 10, characters 11-14:
10 |   type r = M.s t
                ^^^
Error: This type "M.s" should be an instance of type "('a : value)"
       The kind of M.s is M.k
         because of the annotation on the declaration of the type s.
       But the kind of M.s must be a subkind of value
         because of the definition of t at line 9, characters 2-21.
|}]

(*********************************)
(* Test: Recursive module cycles *)

(* A kind alias that refers to a kind from the same recursive module is
   rejected because it would form a cycle. *)
module rec M : sig
  kind_ k = M.k
end = struct
  kind_ k = M.k
end
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module rec M : sig
2 |   kind_ k = M.k
3 | end = struct
4 |   kind_ k = M.k
5 | end
Error: The kind "M.k" is cyclic:
         "M.k" = "M.k"
|}]

(* Cross-module kind cycle: M.k -> N.j -> M.k *)
module rec M : sig
  kind_ k = N.j
end = struct
  kind_ k = N.j
end
and N : sig
  kind_ j = M.k
end = struct
  kind_ j = M.k
end
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module rec M : sig
2 |   kind_ k = N.j
3 | end = struct
4 |   kind_ k = N.j
5 | end
Error: The kind "M.k" is cyclic:
         "M.k" = "N.j",
         "N.j" = "M.k"
|}]

(* Kind cycle with mod bounds *)
module rec M : sig
  kind_ k = M.k mod global
end = struct
  kind_ k = M.k mod global
end
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module rec M : sig
2 |   kind_ k = M.k mod global
3 | end = struct
4 |   kind_ k = M.k mod global
5 | end
Error: The kind "M.k" is cyclic:
         "M.k" = "M.k mod global",
         "M.k mod global" contains "M.k"
|}]

(* A kind alias to a kind defined outside the recursive group is fine. *)
module K : sig
  kind_ j
end = struct
  kind_ j
end

module rec M : sig
  kind_ k = K.j
end = struct
  kind_ k = K.j
end
[%%expect.type {|
module K : sig kind_ j end
module rec M : sig kind_ k = K.j end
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
[%%expect.type {|
module rec M : sig kind_ k = value end
and N : sig kind_ j = M.k end
|}]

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
Lines 1-5, characters 0-3:
1 | module rec A : sig
2 |   kind_ ka = D.kd
3 | end = struct
4 |   kind_ ka = D.kd
5 | end
Error: The kind "A.ka" is cyclic:
         "A.ka" = "D.kd",
         "D.kd" = "C.kc mod many contended",
         "C.kc mod many contended" contains "C.kc",
         "C.kc" = "B.kb",
         "B.kb" = "A.ka mod global",
         "A.ka mod global" contains "A.ka"
|}]

(* Kind cycle through a functor application *)
module F (X : sig kind_ k end) : sig
  kind_ fk = X.k
end = struct
  kind_ fk = X.k
end

module rec A : sig
  kind_ k = F(A).fk mod portable
end = struct
  kind_ k = F(A).fk mod portable
end
[%%expect.error {|
Lines 7-11, characters 0-3:
 7 | module rec A : sig
 8 |   kind_ k = F(A).fk mod portable
 9 | end = struct
10 |   kind_ k = F(A).fk mod portable
11 | end
Error: The kind "A.k" is cyclic:
         "A.k" = "F(A).fk mod portable",
         "F(A).fk mod portable" contains "F(A).fk",
         "F(A).fk" = "A.k"
|}]
[%%expect.type {|
module F : functor (X : sig kind_ k end) -> sig kind_ fk = X.k end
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
[%%expect.type {|
module K : sig kind_ k end
module rec M : sig module M1 = K module M2 : sig kind_ k end end
|}]

(***********************)
(* Test: Strengthening *)

module type S = sig
  module type T = sig kind_ k end
  module M : T
  module N : T
  module Q : T with M
end
[%%expect.type {|
module type S =
  sig
    module type T = sig kind_ k end
    module M : T
    module N : T
    module Q : sig kind_ k = M.k end
  end
|}]

(* Q.k is known to be M.k *)
module F(X : S) = struct
  type t : X.Q.k
  type s : X.M.k = t
end
[%%expect.type {|
module F : functor (X : S) -> sig type t : X.M.k type s = t end
|}]

(* N.k is not *)
module F(X : S) = struct
  type t : X.N.k
  type s : X.M.k = t
end
[%%expect.error {|
Line 3, characters 2-20:
3 |   type s : X.M.k = t
      ^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is X.N.k
         because of the definition of t at line 2, characters 2-16.
       But the kind of type "t" must be a subkind of X.M.k
         because of the definition of s at line 3, characters 2-20.
|}]

(*********************************)
(* Test: arrays and separability *)

(* Since fully abstract kinds aren't separable, you can't have an array of
   them. But you can have an array of a kind with abstract base and the
   appropriate mod bound. *)
kind_ k
type t1 : k
type s1 = t1 array
[%%expect.error {|
Line 3, characters 10-12:
3 | type s1 = t1 array
              ^^
Error: This type "t1" should be an instance of type "('a : any separable)"
       The kind of t1 is k
         because of the definition of t1 at line 2, characters 0-11.
       But the kind of t1 must be a subkind of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
kind_ k
type t1 : k
|}]

type t2 : k mod separable
type s2 = t2 array
[%%expect.type {|
type t2 : k separable
type s2 = t2 array
|}]

type ('a : k mod separable) s3 = 'a array
[%%expect.type {|
type ('a : k separable) s3 = 'a array
|}]

kind_ k' = k mod separable
type t4 : k'
type s4 = t4 array
[%%expect.type {|
kind_ k' = k separable
type t4 : k separable
type s4 = t4 array
|}]

(******************************)
(* Test: Bad product behavior *)

(* We reject this for now. See internal ticket 5769. *)
kind_ k
kind_ k_prod = k & k
[%%expect.error {|
Line 2, characters 15-20:
2 | kind_ k_prod = k & k
                   ^^^^^
Error: Abstract kinds are not yet supported in products.
|}]
[%%expect.type {|
kind_ k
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

type ('a : k2) s
type r = t1 s
type t2 : k2
type q : k2 = t2 t1'
[%%expect.type {|
module type S = sig kind_ k1 type t1 : k1 end
module F :
  functor (X : S) -> sig kind_ k2 = X.k1 type ('a : X.k1) t1' : X.k1 end
kind_ k1
type t1 : k1
kind_ k2 = k1
type ('a : k1) t1' : k1
type ('a : k2) s
type r = t1 s
type t2 : k1
type q = t2 t1'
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
Line 6, characters 11-31:
6 | module M = F(struct type t end)
               ^^^^^^^^^^^^^^^^^^^^
Error: This functor has type
       "functor (X : sig type t end) -> sig kind_ k type t : k with X.t end"
       The parameter cannot be eliminated in the result type.
       Please bind the argument to a module identifier.
|}]
[%%expect.type {|
module F :
  functor (X : sig type t end) -> sig kind_ k type t : k with X.t end
|}]

(* Appears in signature (similar to tests in [generalized-open/gpr1506.ml]) *)
include struct
  open struct
    kind_ k
    type t : k
  end
  type s = t
end
[%%expect.error {|
Lines 2-5, characters 2-5:
2 | ..open struct
3 |     kind_ k
4 |     type t : k
5 |   end
Error: The kind "k" introduced by this open appears in the signature.
Line 6, characters 2-12:
6 |   type s = t
      ^^^^^^^^^^
  The type "s" has no valid kind if "k" is hidden.
|}]

include struct
  open struct
    kind_ k
  end
  kind_ k' = k
end
[%%expect.error {|
Lines 2-4, characters 2-5:
2 | ..open struct
3 |     kind_ k
4 |   end
Error: The kind "k" introduced by this open appears in the signature.
Line 5, characters 2-14:
5 |   kind_ k' = k
      ^^^^^^^^^^^^
  The kind "k'" has no valid definition if "k" is hidden.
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
Line 11, characters 2-12:
11 |   include S2
       ^^^^^^^^^^
Error: Illegal shadowing of included kind "k/2" by "k/1".
Line 10, characters 2-12:
10 |   include S1
       ^^^^^^^^^^
  Kind "k/2" came from this include.
Line 3, characters 2-13:
3 |   type t1 : k
      ^^^^^^^^^^^
  The type "t1" has no valid kind if "k/2" is shadowed.
|}]
[%%expect.type {|
module type S1 = sig kind_ k type t1 : k end
module type S2 = sig kind_ k type t2 : k end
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
[%%expect.type {|
module F : functor (X : sig type t end) -> sig kind_ k end
module M1 : sig type t end
module M2 : sig type t end
module F_M1 : sig kind_ k = F(M1).k end
module F_M1' : sig kind_ k = F(M1).k end
module F_M2 : sig kind_ k = F(M2).k end
module M : sig kind_ k = F_M1.k end
module M : sig kind_ k = F_M1'.k end
|}]

module M : sig kind_ k = F_M2.k end = F_M1
[%%expect.error {|
Line 1, characters 38-42:
1 | module M : sig kind_ k = F_M2.k end = F_M1
                                          ^^^^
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
|}]

(* This is a generative functor - any two applications of it give different [k]s
   *)
module F () = struct
  kind_ k
end

module M1 = F ()
module M2 = F ()

module M : sig kind_ k = M1.k end = M2
[%%expect.error {|
Line 8, characters 36-38:
8 | module M : sig kind_ k = M1.k end = M2
                                        ^^
Error: Signature mismatch:
       Modules do not match:
         sig kind_ k = M2.k end
       is not included in
         sig kind_ k = M1.k end
       Kind declarations do not match:
         kind_ k = M2.k
       is not included in
         kind_ k = M1.k
       Their definitions are not equal.
|}]
[%%expect.type {|
module F : functor () -> sig kind_ k end
module M1 : sig kind_ k end
module M2 : sig kind_ k end
|}]

(* As with types, an applicative functor can't include the output of a
   generative functor that creates a kind. *)

module F_gen () = struct kind_ k end

module F_app (X : sig type s end) = struct
  module M = F_gen ()
end
[%%expect.error {|
Line 4, characters 13-21:
4 |   module M = F_gen ()
                 ^^^^^^^^
Error: This expression creates fresh kinds.
       It is not allowed inside applicative functors.
|}]
[%%expect.type {|
module F_gen : functor () -> sig kind_ k end
|}]

module F_gen (X : sig type s end) () = struct kind_ k end

module F_app (X : sig type s end) = struct
  include X
  include functor F_gen
end
[%%expect.error {|
Line 5, characters 18-23:
5 |   include functor F_gen
                      ^^^^^
Error: This functor creates fresh kinds when applied.
       Including it is not allowed inside applicative functors.
|}]
[%%expect.type {|
module F_gen : functor (X : sig type s end) () -> sig kind_ k end
|}]

(*******************)
(* Test: Shadowing *)

(* As with types, you can't shadow a kind declared in this structure or
   signature. *)
module M = struct
  kind_ k
  kind_ k
end
[%%expect.error {|
Line 3, characters 2-9:
3 |   kind_ k
      ^^^^^^^
Error: Multiple definition of the kind name "k".
       Names must be unique in a given structure or signature.
|}]

module type S = sig
  kind_ k
  kind_ k
end
[%%expect.error {|
Line 3, characters 2-9:
3 |   kind_ k
      ^^^^^^^
Error: Multiple definition of the kind name "k".
       Names must be unique in a given structure or signature.
|}]

(* You can't get around this with an include *)
module M = struct kind_ k end
module M' = struct
  kind_ k
  include M
end
[%%expect.error {|
Line 4, characters 2-11:
4 |   include M
      ^^^^^^^^^
Error: Multiple definition of the kind name "k".
       Names must be unique in a given structure or signature.
|}]
[%%expect.type {|
module M : sig kind_ k end
|}]

module type S = sig kind_ k end
module type S' = sig
  kind_ k
  include S
end
[%%expect.error {|
Line 4, characters 2-11:
4 |   include S
      ^^^^^^^^^
Error: Multiple definition of the kind name "k".
       Names must be unique in a given structure or signature.
|}]
[%%expect.type {|
module type S = sig kind_ k end
|}]

(* Nor an include functor. *)
module F(X : sig kind_ k end) = X

module M = struct
  kind_ k

  include functor F
end
[%%expect.error {|
Line 6, characters 2-19:
6 |   include functor F
      ^^^^^^^^^^^^^^^^^
Error: Multiple definition of the kind name "k".
       Names must be unique in a given structure or signature.
|}]
[%%expect.type {|
module F : functor (X : sig kind_ k end) -> sig kind_ k = X.k end
|}]

(* But you are allowed to shadow something that is itself from an include. *)
module M = struct kind_ k end
module M' = struct
  include M
  kind_ k
end
[%%expect.type {|
module M : sig kind_ k end
module M' : sig kind_ k end
|}]

module type S = sig kind_ k end
module type S' = sig
  include S
  kind_ k
end
[%%expect.type {|
module type S = sig kind_ k end
module type S' = sig kind_ k end
|}]

(* Or an include functor. *)
module F(X : sig kind_ k end) = struct kind_ k2 = X.k end

module M = struct
  kind_ k

  include functor F

  kind_ k2 = value
end
[%%expect.type {|
module F : functor (X : sig kind_ k end) -> sig kind_ k2 = X.k end
module M : sig kind_ k kind_ k2 = value end
|}]

(**************************)
(* Test: [module type of] *)

module M = struct
  kind_ k1
  kind_ k1' = k1

  kind_ k2 = float64
  kind_ k2' = k2 mod global
end

module type S = module type of M
[%%expect.type {|
module M :
  sig
    kind_ k1
    kind_ k1' = k1
    kind_ k2 = float64
    kind_ k2' = float64 mod global
  end
module type S =
  sig
    kind_ k1
    kind_ k1' = k1
    kind_ k2 = float64
    kind_ k2' = float64 mod global
  end
|}]

(***************************************************)
(* Test: GADTs, exhaustiveness, and abstract kinds *)

(* Basic GADT with abstract kind - exhaustiveness warning expected.  When a type
   has an abstract kind, we can't rule out that it might equal another type, so
   pattern matching must be conservative. *)
module M1 : sig
  kind_ k
  type t_k : k
  type ('a : any) t = Int : int t | K : t_k t
  val v : int t
end = struct
  kind_ k = value
  type t_k : k = int
  type ('a : any) t = Int : int t | K : t_k t
  let v = K
end

let f1 (x : int M1.t) = match x with
  | M1.Int -> "int"
[%%expect.warn {|
Lines 13-14, characters 24-19:
13 | ........................match x with
14 |   | M1.Int -> "int"
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "K"
|}]
[%%expect.type {|
module M1 :
  sig
    kind_ k
    type t_k : k
    type ('a : any) t = Int : int t | K : t_k t
    val v : int t
  end
val f1 : int M1.t -> string
|}]

(* Exhaustive match with all constructors - no warning *)
let f2 (x : int M1.t) = match x with
  | M1.Int -> "int"
  | M1.K -> "k"
[%%expect.type {|
val f2 : int M1.t -> string
|}]

(* When the kind is known (not abstract), exhaustiveness works normally *)
module M4 : sig
  kind_ k = float64
  type t_k : k
  type ('a : any) t = Int : int t | K : t_k t
end = struct
  kind_ k = float64
  type t_k : k = float#
  type ('a : any) t = Int : int t | K : t_k t
end

let f4 (x : int M4.t) = match x with
  | M4.Int -> "int"
[%%expect.type {|
module M4 :
  sig
    kind_ k = float64
    type t_k : float64
    type ('a : any) t = Int : int t | K : t_k t
  end
val f4 : int M4.t -> string
|}]

(*********************************************************************)
(* Test: Incompleteness when GADT implies equality of abstract kinds *)

(* When a GADT match implies two types are equal, we might expect to learn their
   kinds are equal, or really that the kinds of both types are the intersection
   of the original kinds of both types. We don't have a way to do this now when
   an abstract kind is involved, so type inference is incomplete in the sense
   that some things the user might expect to be true under a gadt match aren't.

   Type inference around gadts was already incomplete for a bunch of reasons, so
   this isn't surprising or concerning - this test just documents the current
   behavior. *)
module type S = sig
  kind_ k
  type t : k
end

(* This bit works - we can still learn relevant type equations. *)
module F (X : S) (Y : S) = struct
  type ('a : any) repr =
    | X : X.t repr
    | Y : Y.t repr

  let use_y (_ : Y.t repr) : unit = ()
  let use_x (_ : X.t repr) : unit = ()

  let f (x1 : X.t repr) (x2 : X.t repr) (y : Y.t repr) : unit =
    match x1 with
    | X -> ()
    | Y -> (use_y x2; use_x y)
end
[%%expect.type {|
module type S = sig kind_ k type t : k end
module F :
  functor (X : S) (Y : S) ->
    sig
      type ('a : any) repr = X : X.t repr | Y : Y.t repr
      val use_y : Y.t repr -> unit
      val use_x : X.t repr -> unit
      val f : X.t repr -> X.t repr -> Y.t repr -> unit
    end
|}]

(* But we can't directly that [X.t] must have kind [Y.k]. *)
module F2 (X : S) (Y : S) = struct
  type ('a : any) repr =
    | X_val : X.t repr
    | Y_val : Y.t repr

  let f (x : X.t repr) : unit =
    match x with
    | X_val -> ()
    | Y_val ->
      let module M = struct
        type t : Y.k = X.t
      end in
      ()
end
[%%expect.error {|
Line 11, characters 8-26:
11 |         type t : Y.k = X.t
             ^^^^^^^^^^^^^^^^^^
Error: The kind of type "X.t" is X.k
         because of the definition of t at line 3, characters 2-12.
       But the kind of type "X.t" must be a subkind of Y.k
         because of the definition of t at line 11, characters 8-26.
|}]

(***********************************)
(* Test: With kinds and subkinding *)

kind_ k1
kind_ k2
type t1 : k1
type t2 : k2
type ('a : k1) require_k1
[%%expect.type {|
kind_ k1
kind_ k2
type t1 : k1
type t2 : k2
type ('a : k1) require_k1
|}]

(* This could be allowed because [t1]'s kind is [k1] so the with bound doesn't
   actually affect anything, but currently we're conservative. *)
type a : k1 with t1
type b = a require_k1
[%%expect.error {|
Line 2, characters 9-10:
2 | type b = a require_k1
             ^
Error: This type "a" should be an instance of type "('a : k1)"
       The kind of a is k1 with t1
         because of the definition of a at line 1, characters 0-19.
       But the kind of a must be a subkind of k1
         because of the definition of require_k1 at line 5, characters 0-25.
|}]
[%%expect.type {|
type a : k1 with t1
|}]

(* This one should always be rejected. *)
type a : k1 with t2
type b = a require_k1
[%%expect.error {|
Line 2, characters 9-10:
2 | type b = a require_k1
             ^
Error: This type "a" should be an instance of type "('a : k1)"
       The kind of a is k1 with t2
         because of the definition of a at line 1, characters 0-19.
       But the kind of a must be a subkind of k1
         because of the definition of require_k1 at line 5, characters 0-25.
|}]
[%%expect.type {|
type a : k1 with t2
|}]

(* should be rejected *)
type a : k2 with t1 with t2
type b = a require_k1
[%%expect.error {|
Line 2, characters 9-10:
2 | type b = a require_k1
             ^
Error: This type "a" should be an instance of type "('a : k1)"
       The kind of a is k2 with t1 with t2
         because of the definition of a at line 1, characters 0-27.
       But the kind of a must be a subkind of k1
         because of the definition of require_k1 at line 5, characters 0-25.
|}]
[%%expect.type {|
type a : k2 with t1 with t2
|}]

(* should be accepted *)
module M : sig
  type a : immutable_data with t1 with t2
end = struct
  type a : immutable_data with t1 with t2
end
[%%expect.type {|
module M : sig type a : immutable_data with t1 with t2 end
|}]

(* Propagation against an abstract kind infers constant bounds, while
   preserving arguments already bounded by that kind. *)
type ('a : any) with_k1 : k1 with 'a
[%%expect.type {|
type ('a : any) with_k1 : k1 with 'a
|}]

type 'a inferred = 'a with_k1 require_k1
[%%expect.error {|
Line 1, characters 19-29:
1 | type 'a inferred = 'a with_k1 require_k1
                       ^^^^^^^^^^
Error: This type "'a with_k1" should be an instance of type "('b : k1)"
       The kind of 'a with_k1 is k1 with 'a
         because of the definition of with_k1 at line 1, characters 0-36.
       But the kind of 'a with_k1 must be a subkind of k1
         because of the definition of require_k1 at line 5, characters 0-25.
|}]

type ('a : k1) preserved = 'a with_k1 require_k1
[%%expect.error {|
Line 1, characters 27-37:
1 | type ('a : k1) preserved = 'a with_k1 require_k1
                               ^^^^^^^^^^
Error: This type "'a with_k1" should be an instance of type "('b : k1)"
       The kind of 'a with_k1 is k1 with 'a
         because of the definition of with_k1 at line 1, characters 0-36.
       But the kind of 'a with_k1 must be a subkind of k1
         because of the definition of require_k1 at line 5, characters 0-25.
|}]

type rejected = (int -> int) with_k1 require_k1
[%%expect.error {|
Line 1, characters 16-36:
1 | type rejected = (int -> int) with_k1 require_k1
                    ^^^^^^^^^^^^^^^^^^^^
Error: This type "(int -> int) with_k1" should be an instance of type "('a : k1)"
       The kind of (int -> int) with_k1 is k1 with 'a
         because of the definition of with_k1 at line 1, characters 0-36.
       But the kind of (int -> int) with_k1 must be a subkind of k1
         because of the definition of require_k1 at line 5, characters 0-25.
|}]

type ('a : k1) t : immutable_data with 'a
type ('a : k1) u : immutable_data = 'a t
[%%expect.error {|
Line 2, characters 0-40:
2 | type ('a : k1) u : immutable_data = 'a t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a t" is immutable_data with 'a
         because of the definition of t at line 1, characters 0-41.
       But the kind of type "'a t" must be a subkind of immutable_data
         because of the definition of u at line 2, characters 0-40.
|}]
[%%expect.type {|
type ('a : k1) t : immutable_data with 'a
|}]

(***************************************)
(* Test: Lack of short paths for kinds *)

(* built-in jkinds get printed as their nice names *)
type t : mutable_data mod contended
[%%expect.type {|
type t : sync_data
|}]

(* But there's no similar facility for user-defined names *)
kind_ my_kind = value mod portable
type t : value mod portable
[%%expect.type {|
kind_ my_kind = value mod portable
type t : value mod portable
|}]

(*********************************************************)
(* Test: You can't omit a kind in a functor application. *)
module F(X : sig kind_ k end) = struct end [@@warning "-191"]

module M = F(struct end)
[%%expect.error {|
Line 3, characters 11-24:
3 | module M = F(struct end)
               ^^^^^^^^^^^^^
Error: Modules do not match: sig end is not included in sig kind_ k end
     The kind "k" is required but not provided
|}]
[%%expect.type {|
module F : functor (X : sig kind_ k end) -> sig end
|}]

(*************************************************)
(* Test: substitutions happen on jkinds in tvars *)

(* For the below to pass the module inclusion check, we must subst the abstract
   kind in one of the signatures to be the same as the other. If we failed to do
   that in tvars, the below will fail when the inclusion check compares the
   parameters of the typedecls. *)
module M : sig
  kind_ k
  type ('a : k) t
end = struct
  kind_ k
  type ('a : k) t
end
[%%expect.type {|
module M : sig kind_ k type ('a : k) t end
|}]

(*********************************************************)
(* Test: Hidden recursive-module cycles through abstraction *)

(* This cycle is hidden by an abstract recursive signature. *)
module rec Hidden_a : sig
  kind_ ka = Hidden_b.kb
end = struct
  kind_ ka = Hidden_b.kb
end
and Hidden_b : sig
  kind_ kb
end = struct
  kind_ kb = Hidden_a.ka
end
[%%expect.type {|
module rec Hidden_a : sig kind_ ka = Hidden_b.kb end
and Hidden_b : sig kind_ kb end
|}]

(* This cycle is rejected when both aliases carry the same bound. *)
module rec Hidden_bounds_a : sig
  kind_ ka = Hidden_bounds_b.kb mod global
end = struct
  kind_ ka = Hidden_bounds_b.kb mod global
end
and Hidden_bounds_b : sig
  kind_ kb = Hidden_bounds_a.ka mod global
end = struct
  kind_ kb = Hidden_bounds_a.ka mod global
end
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module rec Hidden_bounds_a : sig
2 |   kind_ ka = Hidden_bounds_b.kb mod global
3 | end = struct
4 |   kind_ ka = Hidden_bounds_b.kb mod global
5 | end
Error: The kind "Hidden_bounds_a.ka" is cyclic:
         "Hidden_bounds_a.ka" = "Hidden_bounds_b.kb mod global",
         "Hidden_bounds_b.kb mod global" contains "Hidden_bounds_b.kb",
         "Hidden_bounds_b.kb" = "Hidden_bounds_a.ka mod global",
         "Hidden_bounds_a.ka mod global" contains "Hidden_bounds_a.ka"
|}]

module rec Hidden_nested : sig
  module A : sig
    kind_ k
  end
  kind_ k = A.k
end = struct
  module A = struct
    kind_ k = Hidden_nested.k
  end
  kind_ k = A.k
end
[%%expect.type {|
module rec Hidden_nested : sig module A : sig kind_ k end kind_ k = A.k end
|}]

(* This self alias is hidden by an abstract recursive signature. *)
module rec Hidden_self : sig
  kind_ k
end = struct
  kind_ k = Hidden_self.k
end
[%%expect.type {|
module rec Hidden_self : sig kind_ k end
|}]

module rec Hidden_local_mty_a : sig
  module type T = sig
    kind_ k
  end
  module X : T
  kind_ ka = X.k
end = struct
  module type T = sig
    kind_ k
  end
  module X = struct
    kind_ k = Hidden_local_mty_b.kb
  end
  kind_ ka = X.k
end
and Hidden_local_mty_b : sig
  kind_ kb = Hidden_local_mty_a.ka
end = struct
  kind_ kb = Hidden_local_mty_a.ka
end
[%%expect.type {|
module rec Hidden_local_mty_a :
  sig module type T = sig kind_ k end module X : T kind_ ka = X.k end
and Hidden_local_mty_b : sig kind_ kb = Hidden_local_mty_a.ka end
|}]

(* This cycle is rejected when the local module type exposes the alias. *)
module rec Visible_local_mty_a : sig
  module type T = sig
    kind_ k = Visible_local_mty_b.kb
  end
  module X : T
  kind_ ka = X.k
end = struct
  module type T = sig
    kind_ k = Visible_local_mty_b.kb
  end
  module X = struct
    kind_ k = Visible_local_mty_b.kb
  end
  kind_ ka = X.k
end
and Visible_local_mty_b : sig
  kind_ kb = Visible_local_mty_a.ka
end = struct
  kind_ kb = Visible_local_mty_a.ka
end
[%%expect.error {|
Lines 1-15, characters 0-3:
 1 | module rec Visible_local_mty_a : sig
 2 |   module type T = sig
 3 |     kind_ k = Visible_local_mty_b.kb
 4 |   end
 5 |   module X : T
...
12 |     kind_ k = Visible_local_mty_b.kb
13 |   end
14 |   kind_ ka = X.k
15 | end
Error: The kind "Visible_local_mty_a.X.k" is cyclic:
         "Visible_local_mty_a.X.k" = "Visible_local_mty_b.kb",
         "Visible_local_mty_b.kb" = "Visible_local_mty_a.ka",
         "Visible_local_mty_a.ka" = "Visible_local_mty_a.X.k"
|}]

(************************************************************)
(* Test: Asymmetric GADT refinement of abstract-kind equalities *)
(* Upshot: GADT pattern matching refines the kinds of abstract types,
   but it does currently *not* refine the kind variables.
   Doing so in the future would be safe, but we would have to be
   very careful in combination with the above hidden recursive cycles:
   if GADT matching refined kind variables, we could expose the
   hidden cycles, and the typechecker could then go into an infinite
   loop if it is not carefully rewritten to handle cycles.
   This is probably doable (after all, it works for rectypes),
   but not worth the effort right now. *)

(* Set up two abstract kinds with equal concrete definitions. *)
type ('a : any, 'b : any) branch_eq = Refl : ('x : any). ('x, 'x) branch_eq
module type Branch_empty = sig end

module Branch_kinds : sig
  kind_ k1
  kind_ k2
  type t1 : k1
  type t2 : k2
  val eq12 : (t1, t2) branch_eq
end = struct
  kind_ k1 = float64
  kind_ k2 = float64
  type t1 = float#
  type t2 = float#
  let eq12 = Refl
end
[%%expect.type {|
type ('a : any, 'b : any) branch_eq = Refl : ('x : any). ('x, 'x) branch_eq
module type Branch_empty = sig end
module Branch_kinds :
  sig
    kind_ k1
    kind_ k2
    type t1 : k1
    type t2 : k2
    val eq12 : (t1, t2) branch_eq
  end
|}]

type ('a : Branch_kinds.k1) branch_needs_k1
type ('a : Branch_kinds.k2) branch_needs_k2
[%%expect.type {|
type ('a : Branch_kinds.k1) branch_needs_k1
type ('a : Branch_kinds.k2) branch_needs_k2
|}]

(* Without a match, t2 does not satisfy k1. *)
let _ =
  (module struct
    type bad = Branch_kinds.t2 branch_needs_k1
  end : Branch_empty)
[%%expect.error {|
Line 3, characters 15-30:
3 |     type bad = Branch_kinds.t2 branch_needs_k1
                   ^^^^^^^^^^^^^^^
Error: This type "Branch_kinds.t2" should be an instance of type
         "('a : Branch_kinds.k1)"
       The kind of Branch_kinds.t2 is Branch_kinds.k2
         because of the definition of t2 at line 8, characters 2-14.
       But the kind of Branch_kinds.t2 must be a subkind of Branch_kinds.k1
         because of the definition of branch_needs_k1 at line 1, characters 0-43.
|}]

(* Inside the match, t2 satisfies k1 but t1 still does not satisfy k2. *)
let _ =
  match Branch_kinds.eq12 with
  | Refl ->
    (module struct
      type now_ok_1 = Branch_kinds.t2 branch_needs_k1
      type now_ok_2 = Branch_kinds.t2 branch_needs_k2
      type still_bad = Branch_kinds.t1 branch_needs_k2
    end : Branch_empty)
[%%expect.error {|
Line 7, characters 23-38:
7 |       type still_bad = Branch_kinds.t1 branch_needs_k2
                           ^^^^^^^^^^^^^^^
Error: This type "Branch_kinds.t1" should be an instance of type
         "('a : Branch_kinds.k2)"
       The kind of Branch_kinds.t1 is Branch_kinds.k1
         because of the definition of t1 at line 7, characters 2-14.
       But the kind of Branch_kinds.t1 must be a subkind of Branch_kinds.k2
         because of the definition of branch_needs_k2 at line 2, characters 0-43.
|}]

module Branch_kinds_extra : sig
  kind_ k1
  kind_ k2
  type t1 : k1
  type t1' : k1
  type t2 : k2
  type t2' : k2
  val eq12 : (t1, t2) branch_eq
end = struct
  kind_ k1 = float64
  kind_ k2 = float64
  type t1 = float#
  type t1' = float#
  type t2 = float#
  type t2' = float#
  let eq12 = Refl
end
[%%expect.type {|
module Branch_kinds_extra :
  sig
    kind_ k1
    kind_ k2
    type t1 : k1
    type t1' : k1
    type t2 : k2
    type t2' : k2
    val eq12 : (t1, t2) branch_eq
  end
|}]

(* Add more types at the same abstract kinds. *)
type ('a : Branch_kinds_extra.k1) branch_needs_k1_extra
[%%expect.type {|
type ('a : Branch_kinds_extra.k1) branch_needs_k1_extra
|}]

(* The refinement does *not* apply to a different type at k2. *)
let _ =
  match Branch_kinds_extra.eq12 with
  | Refl ->
    (module struct
      type test_t2 = Branch_kinds_extra.t2 branch_needs_k1_extra
      type test_t2' = Branch_kinds_extra.t2' branch_needs_k1_extra
    end : Branch_empty)
[%%expect.error {|
Line 6, characters 22-44:
6 |       type test_t2' = Branch_kinds_extra.t2' branch_needs_k1_extra
                          ^^^^^^^^^^^^^^^^^^^^^^
Error: This type "Branch_kinds_extra.t2'" should be an instance of type
         "('a : Branch_kinds_extra.k1)"
       The kind of Branch_kinds_extra.t2' is Branch_kinds_extra.k2
         because of the definition of t2' at line 7, characters 2-15.
       But the kind of Branch_kinds_extra.t2' must be a subkind of
           Branch_kinds_extra.k1
         because of the definition of branch_needs_k1_extra at line 1, characters 0-55.
|}]

(***************************************************)
(* Test: Include and open bring kinds into scope *)

module K = struct
  kind_ k_open = any
end
[%%expect.type {|
module K : sig kind_ k_open = any end
|}]

module Include_abstract_kind = struct
  include K
  type ('a : k_open) t
end
[%%expect.type {|
module Include_abstract_kind : sig kind_ k_open = any type ('a : any) t end
|}]

module Open_abstract_kind_test = struct
  open K
  type ('a : k_open) t
end
[%%expect.type {|
module Open_abstract_kind_test : sig type ('a : any) t end
|}]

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
[%%expect.type {|
type ('a : any) id
module F :
  functor (X : sig kind_ ka end) ->
    sig val mk : ('a : X.ka). 'a id -> 'a id end
|}]

module _ = F (struct kind_ ka = value_or_null end)
module M = F (struct kind_ ka = any end)
[%%expect.type {|
module M : sig val mk : ('a : any). 'a id -> 'a id end
|}]

let foo : ('a : any). 'a id -> 'a id = M.mk
[%%expect.type {|
val foo : ('a : any). 'a id -> 'a id
|}]

(************************************************************)
(* Test: Sharing a mutable cell across functor applications *)

let cell = ref (None : (_ : any) id option)

module G (X : sig kind_ ka end) = struct
  let c = (cell : (_ : X.ka) id option ref)
end
[%%expect.error {|
Line 4, characters 11-15:
4 |   let c = (cell : (_ : X.ka) id option ref)
               ^^^^
Error: The value "cell" has type "'weak1 id option ref"
       but an expression was expected of type "'a id option ref"
       The kind constructor "X.ka" would escape its scope
|}]
[%%expect.type {|
val cell : '_weak1 id option ref
|}]

(*******************************************************************)
(* Test: A kind that escapes its scope is replaced by its expansion *)

let cell_manifest = ref (None : (_ : any) id option)

module G_manifest (X : sig end) = struct
  kind_ k = immediate
  let c = (cell_manifest : (_ : k) id option ref)
end
[%%expect.type {|
val cell_manifest : '_weak2 id option ref
module G_manifest :
  functor (X : sig end) ->
    sig kind_ k = immediate val c : '_weak2 id option ref end
|}]

(* [k] is out of scope here, so the kind of [cell_manifest]'s variable should
   be [immediate]. *)
let require_immediate (_ : ('a : immediate) id option ref) = ()
let () = require_immediate cell_manifest
[%%expect.type {|
val require_immediate : ('a : immediate). 'a id option ref -> unit
|}]

module A_manifest = G_manifest (struct end)
module B_manifest = G_manifest (struct end)
let () = A_manifest.c := (None : int id option)
let () = B_manifest.c := (None : bool id option)
[%%expect.error {|
Line 4, characters 25-48:
4 | let () = B_manifest.c := (None : bool id option)
                             ^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "bool id option"
       but an expression was expected of type "int id option"
       Type "bool" is not compatible with type "int"
|}]
[%%expect.type {|
module A_manifest : sig kind_ k = immediate val c : '_weak2 id option ref end
module B_manifest : sig kind_ k = immediate val c : '_weak2 id option ref end
|}]

(* Modal bounds are preserved -- expanding [k] should lead to an error *)
type ('a : any) id = 'a
let cell_p = ref (None : (_ : any) id option)
module G_p (X : sig end) = struct
  kind_ k = value mod portable
  let c = (cell_p : (_ : k) id option ref)
end
let () = cell_p := (None : (int -> int) id option)
[%%expect.error {|
Line 7, characters 19-50:
7 | let () = cell_p := (None : (int -> int) id option)
                       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "(int -> int) id option"
       but an expression was expected of type "'weak4 id id option"
       Type "(int -> int) id" = "int -> int" is not compatible with type
         "'weak4 id id" = "'weak4"
       The kind of int -> int is value non_float mod aliased immutable
         because it's a function type.
       But the kind of int -> int must be a subkind of value mod portable
         because of the annotation on the wildcard _ at line 5, characters 20-27.
|}]
[%%expect.principal {|
type ('a : any) id = 'a

val cell_p : '_weak3 id option ref

module G_p :
  functor (X : sig end) ->
    sig kind_ k = value mod portable val c : '_weak4 id option ref end

Line 7, characters 19-50:
7 | let () = cell_p := (None : (int -> int) id option)
                       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "(int -> int) id option"
       but an expression was expected of type "'weak4 id id id option"
       Type "(int -> int) id" = "int -> int" is not compatible with type
         "'weak4 id id id" = "'weak4"
       The kind of int -> int is value non_float mod aliased immutable
         because it's a function type.
       But the kind of int -> int must be a subkind of value mod portable
         because of the annotation on the wildcard _ at line 5, characters 20-27.
|}]
[%%expect.type {|
type ('a : any) id = 'a
val cell_p : '_weak3 id option ref
module G_p :
  functor (X : sig end) ->
    sig kind_ k = value mod portable val c : '_weak4 id option ref end
|}]

(************************************************************************)
(* Test: Refining the kind of an outer variable can't make a kind escape *)

let cell_refine = ref (None : (_ : any) id option)

(* Unification gives [cell_refine]'s variable the kind of the inner variable,
   rather than lowering the level of the inner variable. *)
module G_refine (X : sig kind_ ka end) = struct
  let () = cell_refine := (None : (_ : X.ka) id option)
  let c = cell_refine
end
module K_refine = struct kind_ ka = value end
module A_refine = G_refine (K_refine)
module B_refine = G_refine (K_refine)
let () = A_refine.c := (None : int id option)
let () = B_refine.c := (None : bool id option)
[%%expect.error {|
Line 6, characters 26-55:
6 |   let () = cell_refine := (None : (_ : X.ka) id option)
                              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "'a option"
       but an expression was expected of type "'weak5 id option"
       Type "'a" is not compatible with type "'weak5 id" = "'weak5"
       The kind constructor "X.ka" would escape its scope

Line 10, characters 18-26:
10 | module A_refine = G_refine (K_refine)
                       ^^^^^^^^
Error: Unbound module "G_refine"
Hint:    Did you mean "K_refine"?

Line 11, characters 18-26:
11 | module B_refine = G_refine (K_refine)
                       ^^^^^^^^
Error: Unbound module "G_refine"
Hint:    Did you mean "K_refine"?

Line 12, characters 9-17:
12 | let () = A_refine.c := (None : int id option)
              ^^^^^^^^
Error: Unbound module "A_refine"
Hint:    Did you mean "K_refine"?

Line 13, characters 9-17:
13 | let () = B_refine.c := (None : bool id option)
              ^^^^^^^^
Error: Unbound module "B_refine"
Hint:    Did you mean "K_refine"?
|}]
[%%expect.type {|
val cell_refine : '_weak5 id option ref
module K_refine : sig kind_ ka = value end
|}]

let f_refine (x : (_ : any) id option ref) =
  let module G (X : sig kind_ ka end) = struct
    let () = x := (None : (_ : X.ka) id option)
  end in
  ()
[%%expect.error {|
Line 3, characters 18-47:
3 |     let () = x := (None : (_ : X.ka) id option)
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "'a option"
       but an expression was expected of type "'b id option"
       Type "'a" is not compatible with type "'b id" = "'b"
       The kind constructor "X.ka" would escape its scope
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
Lines 2-6, characters 2-5:
2 | ..let module M = struct
3 |     kind_ k
4 |     let r = ref (None : (_ : k) id option)
5 |   end in
6 |   M.r
Error: The type of this module,
       sig kind_ k val r : '_weak6 id option ref end,
       contains a non-generalized variable "'_weak6" of kind "k".
       The kind constructor "k" would escape its scope.
|}]

(* [k] has a manifest, so the variable can be given its expansion, and [r] and
   [get] must keep sharing it. *)
module M_manifest_local = struct
  kind_ k = value
  let r = ref (None : (_ : k) id option)
  let get () = !r
end
let () = M_manifest_local.r := (None : int id option)
let (_ : bool id option) = M_manifest_local.get ()
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module M_manifest_local = struct
2 |   kind_ k = value
3 |   let r = ref (None : (_ : k) id option)
4 |   let get () = !r
5 | end
Error: The type of this module,
       sig
         kind_ k = value
         val r : '_weak7 id option ref
         val get : unit -> '_weak7 id option
       end, contains a non-generalized variable "'_weak7" of kind "k".
       The kind constructor "k" would escape its scope.

Line 6, characters 9-25:
6 | let () = M_manifest_local.r := (None : int id option)
             ^^^^^^^^^^^^^^^^
Error: Unbound module "M_manifest_local"

Line 7, characters 27-43:
7 | let (_ : bool id option) = M_manifest_local.get ()
                               ^^^^^^^^^^^^^^^^
Error: Unbound module "M_manifest_local"
|}]

module M_abstract_local = struct
  kind_ k
  type t : k
  let r = ref (None : (_ : k) id option)
end
let () = M_abstract_local.r := (None : M_abstract_local.t id option)
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module M_abstract_local = struct
2 |   kind_ k
3 |   type t : k
4 |   let r = ref (None : (_ : k) id option)
5 | end
Error: The type of this module,
       sig kind_ k type t : k val r : '_weak8 id option ref end,
       contains a non-generalized variable "'_weak8" of kind "k".
       The kind constructor "k" would escape its scope.

Line 6, characters 9-25:
6 | let () = M_abstract_local.r := (None : M_abstract_local.t id option)
             ^^^^^^^^^^^^^^^^
Error: Unbound module "M_abstract_local"
|}]

module G_local (X : sig kind_ ka end) = struct
  let c = ref (None : (_ : X.ka) id option)
  let get () = !c
end
module K_local = struct kind_ ka = value end
module A_local = G_local (K_local)
let () = A_local.c := (None : int id option)
let (_ : bool id option) = A_local.get ()
module M_include_functor = struct
  kind_ ka = value
  include functor G_local
end
let () = M_include_functor.c := (None : int id option)
let (_ : bool id option) = M_include_functor.get ()
[%%expect.error {|
Lines 1-4, characters 0-3:
1 | module G_local (X : sig kind_ ka end) = struct
2 |   let c = ref (None : (_ : X.ka) id option)
3 |   let get () = !c
4 | end
Error: The type of this module,
       functor (X : sig kind_ ka end) ->
         sig
           val c : '_weak9 id option ref
           val get : unit -> '_weak9 id option
         end,
       contains a non-generalized variable "'_weak9" of kind "X.ka".
       The kind constructor "X.ka" would escape its scope.

Line 6, characters 17-24:
6 | module A_local = G_local (K_local)
                     ^^^^^^^
Error: Unbound module "G_local"
Hint:    Did you mean "K_local"?

Line 7, characters 9-16:
7 | let () = A_local.c := (None : int id option)
             ^^^^^^^
Error: Unbound module "A_local"
Hint:    Did you mean "K_local"?

Line 8, characters 27-34:
8 | let (_ : bool id option) = A_local.get ()
                               ^^^^^^^
Error: Unbound module "A_local"
Hint:    Did you mean "K_local"?

Line 11, characters 18-25:
11 |   include functor G_local
                       ^^^^^^^
Error: Unbound module "G_local"
Hint:    Did you mean "K_local"?

Line 13, characters 9-26:
13 | let () = M_include_functor.c := (None : int id option)
              ^^^^^^^^^^^^^^^^^
Error: Unbound module "M_include_functor"

Line 14, characters 27-44:
14 | let (_ : bool id option) = M_include_functor.get ()
                                ^^^^^^^^^^^^^^^^^
Error: Unbound module "M_include_functor"
|}]
[%%expect.type {|
module K_local : sig kind_ ka = value end
|}]

module type Empty = sig end
let p_package =
  (module struct
    kind_ k
    let r = ref (None : (_ : k) id option)
  end : Empty)
[%%expect.error {|
Lines 3-6, characters 10-5:
3 | ..........struct
4 |     kind_ k
5 |     let r = ref (None : (_ : k) id option)
6 |   end.........
Error: The type of this module,
       sig kind_ k val r : '_weak10 id option ref end,
       contains a non-generalized variable "'_weak10" of kind "k".
       The kind constructor "k" would escape its scope.
|}]
[%%expect.type {|
module type Empty = sig end
|}]

(*********************************************************************)
(* Test: Applying an anonymous functor doesn't split a weak variable *)

(* Unlike the tests above, no kind escapes its scope here, so the scope checks
   won't fix this one and it will probably need an additional fix. Applying the
   functor substitutes [K_anon] for [X] in its result, and [Subst] copies the
   weak variable separately for [c] and [get]. *)
module K_anon = struct kind_ ka = value end
module A_anon =
  (functor (X : sig kind_ ka end) -> struct
    let c = ref (None : (_ : X.ka) id option)
    let get () = !c
  end) (K_anon)
let () = A_anon.c := (None : int id option)
let (_ : bool id option) = A_anon.get ()
[%%expect.error {|
>> Fatal error: Subst.typexp: weak variable copy
Uncaught exception: Misc.Fatal_error

Line 7, characters 9-15:
7 | let () = A_anon.c := (None : int id option)
             ^^^^^^
Error: Unbound module "A_anon"
Hint:    Did you mean "K_anon"?

Line 8, characters 27-33:
8 | let (_ : bool id option) = A_anon.get ()
                               ^^^^^^
Error: Unbound module "A_anon"
Hint:    Did you mean "K_anon"?
|}]
[%%expect.type {|
module K_anon : sig kind_ ka = value end
|}]

(* As above, but with an anonymous argument. *)
module A_anon_arg =
  (functor (X : sig kind_ ka end) -> struct
    let c = ref (None : (_ : X.ka) id option)
    let get () = !c
  end) (struct kind_ ka = value end)
let () = A_anon_arg.c := (None : int id option)
let (_ : bool id option) = A_anon_arg.get ()
[%%expect.error {|
>> Fatal error: Ctype.nondep_type_rec: weak variable copy
Uncaught exception: Misc.Fatal_error

Line 6, characters 9-19:
6 | let () = A_anon_arg.c := (None : int id option)
             ^^^^^^^^^^
Error: Unbound module "A_anon_arg"

Line 7, characters 27-37:
7 | let (_ : bool id option) = A_anon_arg.get ()
                               ^^^^^^^^^^
Error: Unbound module "A_anon_arg"
|}]

(* As above, but with an [include functor] application. *)
module M_include_anon_functor = struct
  kind_ ka = value
  include functor (functor (X : sig kind_ ka end) -> struct
    let c = ref (None : (_ : X.ka) id option)
    let get () = !c
  end)
end
let () = M_include_anon_functor.c := (None : int id option)
let (_ : bool id option) = M_include_anon_functor.get ()
[%%expect.error {|
>> Fatal error: Ctype.nondep_type_rec: weak variable copy
Uncaught exception: Misc.Fatal_error

Line 8, characters 9-31:
8 | let () = M_include_anon_functor.c := (None : int id option)
             ^^^^^^^^^^^^^^^^^^^^^^
Error: Unbound module "M_include_anon_functor"

Line 9, characters 27-49:
9 | let (_ : bool id option) = M_include_anon_functor.get ()
                               ^^^^^^^^^^^^^^^^^^^^^^
Error: Unbound module "M_include_anon_functor"
|}]

(* Universal variables are never weak, so these examples should succeed. *)
type ('a : any) id = 'a

module G_u (X : sig kind_ ka end) = struct
  let c = ref None
  let () = c := Some (fun (_ : ('a : X.ka). 'a id -> unit) -> ())
end
[%%expect.type {|
type ('a : any) id = 'a
module G_u :
  functor (X : sig kind_ ka end) ->
    sig val c : ((('a : X.ka). 'a id -> unit) -> unit) option ref end
|}]

module A_u = G_u (struct kind_ ka = value end)
[%%expect.type {|
module A_u : sig val c : (('a. 'a id -> unit) -> unit) option ref end
|}]

module K_u = struct kind_ ka = value end
module B_u = G_u (K_u)
[%%expect.type {|
module K_u : sig kind_ ka = value end
module B_u : sig val c : (('a. 'a id -> unit) -> unit) option ref end
|}]

(****************************************************)
(* Test: Kinds of universal variables cannot escape *)

module type S = sig kind_ k type t : k end
type ('a : any) id
[%%expect.type {|
module type S = sig kind_ k type t : k end
type ('a : any) id
|}]

let f (module M : S) (x : ('a : M.k). 'a id -> unit) = ()
[%%expect.error {|
Line 1, characters 22-51:
1 | let f (module M : S) (x : ('a : M.k). 'a id -> unit) = ()
                          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This pattern matches values of type "('a : M.k). 'a id -> unit"
       but a pattern was expected which matches values of type "'b"
       The kind constructor "M.k" would escape its scope
|}]

let f (module M : S) (x : (type : M.k) id) = ()
[%%expect.error {|
Line 1, characters 21-42:
1 | let f (module M : S) (x : (type : M.k) id) = ()
                         ^^^^^^^^^^^^^^^^^^^^^
Error: This pattern matches values of type "(type : M.k) id"
       but a pattern was expected which matches values of type "'a"
       The kind constructor "M.k" would escape its scope
|}]

(*****************************************************)
(* Test: Paths are substituted in [(type : k)] types *)

module rec Rec : sig
  kind_ k
  type a = (type : k)
end = Rec
[%%expect.type {|
module rec Rec : sig kind_ k type a = (type : k) end
|}]

module Use_rec : sig
  type t : Rec.k
end = struct
  type t = Rec.a
end
[%%expect.type {|
module Use_rec : sig type t : Rec.k end
|}]

module Plain = struct
  kind_ k
  type a = (type : k)
end
[%%expect.type {|
module Plain : sig kind_ k type a = (type : k) end
|}]

module Use_plain : sig
  type t : Plain.k
end = struct
  type t = Plain.a
end
[%%expect.type {|
module Use_plain : sig type t : Plain.k end
|}]

(**************************************************************)
(* Test: nondep handles abstract kinds in [(type : k)] types *)

module F2 (X : sig kind_ k end) = struct
  type t = (type : X.k)
end
[%%expect.type {|
module F2 : functor (X : sig kind_ k end) -> sig type t = (type : X.k) end
|}]

module App = F2 (struct kind_ k end)
[%%expect.error {|
Line 1, characters 13-36:
1 | module App = F2 (struct kind_ k end)
                 ^^^^^^^^^^^^^^^^^^^^^^^
Error: This functor has type
       "functor (X : sig kind_ k end) -> sig type t = (type : X.k) end"
       The parameter cannot be eliminated in the result type.
       Please bind the argument to a module identifier.
|}]

(* Here the [(type : X.k)] only occurs nested inside the manifest, not in the
   kind of [t] itself, so nondep must erase it from the manifest. *)

type ('a : any) box : value

module G2 (X : sig kind_ k end) = struct
  type t = (type : X.k) box
end
[%%expect.type {|
type ('a : any) box
module G2 :
  functor (X : sig kind_ k end) -> sig type t = (type : X.k) box end
|}]

module AppG = G2 (struct kind_ k end)
[%%expect.type {|
module AppG : sig type t end
|}]

type u = AppG.t
[%%expect.type {|
type u = AppG.t
|}]

(***************************************************)
(* Test: kind abbreviations in signature inclusion *)

(* The two kinds only differ in mod bounds, which should be rejected by module
   inclusion check, through the abbreviation. *)

kind_ portable_value = value mod portable

module type Portable_id = sig
  val id : ('a : portable_value). 'a -> 'a
end

module type Value_id = sig
  val id : ('a : value). 'a -> 'a
end

module Bad_widen (X : Portable_id) : Value_id = X
[%%expect.error {|
Line 11, characters 48-49:
11 | module Bad_widen (X : Portable_id) : Value_id = X
                                                     ^
Error: Signature mismatch:
       Modules do not match:
         sig val id : ('a : value mod portable). 'a -> 'a end
       is not included in
         Value_id
       Values do not match:
         val id : ('a : value mod portable). 'a -> 'a
       is not included in
         val id : 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The kind of 'a is value
         because of the definition of id at line 8, characters 2-33.
       But the kind of 'a must be a subkind of value mod portable
         because of the definition of id at line 4, characters 2-42.
|}]
[%%expect.type {|
kind_ portable_value = value mod portable
module type Portable_id =
  sig val id : ('a : value mod portable). 'a -> 'a end
module type Value_id = sig val id : 'a -> 'a end
|}]

module Ok_narrow (X : Value_id) : Portable_id = X
[%%expect.type {|
module Ok_narrow : functor (X : Value_id) -> Portable_id
|}]

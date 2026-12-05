(* TEST
 flags = "-extension layouts_alpha";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-gadts/index_compatibility.ml, an expect test. *)

(* Which GADT constructors a match must cover depends on whether their indices
   may be equal ([Ctype.mcomp]). In each case below, [f] only handles [A], so
   the match is exhaustive iff the index of [B] is incompatible with that of
   [A]. The indices are wrapped in a polymorphic variant, so that their
   comparison isn't decided by unification alone. *)

(* Structural types. *)

type _ t = A : [`X of int * int] t | B : [`X of int * string] t
[%%expect.type {|
type _ t = A : [ `X of int * int ] t | B : [ `X of int * string ] t
|}]
let f : [`X of int * int] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int * int ] t -> unit
|}]


type _ t = A : [`X of int * int] t | B : [`X of int * int * int] t
[%%expect.type {|
type _ t = A : [ `X of int * int ] t | B : [ `X of int * int * int ] t
|}]
let f : [`X of int * int] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int * int ] t -> unit
|}]


type _ t = A : [`X of x:int * y:int] t | B : [`X of x:int * z:int] t
[%%expect.type {|
type _ t = A : [ `X of x:int * y:int ] t | B : [ `X of x:int * z:int ] t
|}]
let f : [`X of x:int * y:int] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of x:int * y:int ] t -> unit
|}]


type _ t = A : [`X of int -> int] t | B : [`X of ?l:int -> int] t
[%%expect.type {|
type _ t = A : [ `X of int -> int ] t | B : [ `X of ?l:int -> int ] t
|}]
let f : [`X of int -> int] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int -> int ] t -> unit
|}]


(* Objects with different methods are incompatible, also when one is open. *)

type _ t = A : [`X of < m : int > ] t | B : [`X of < n : int > ] t
[%%expect.type {|
type _ t = A : [ `X of < m : int > ] t | B : [ `X of < n : int > ] t
|}]
let f : [`X of < m : int > ] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of < m : int > ] t -> unit
|}]


type _ t = A : [`X of < m : int; .. > ] t | B : [`X of < n : int > ] t
[%%expect.type {|
type _ t = A : [ `X of < m : int; .. > ] t | B : [ `X of < n : int > ] t
|}]
let f : [`X of < n : int > ] t -> unit = function B -> ()
[%%expect.type {|
val f : [ `X of < n : int > ] t -> unit
|}]


type _ t = A : [`X of < m : int; n : int > ] t | B : [`X of < m : string > ] t
[%%expect.type {|
type _ t =
    A : [ `X of < m : int; n : int > ] t
  | B : [ `X of < m : string > ] t
|}]
let f : [`X of < m : string > ] t -> unit = function B -> ()
[%%expect.type {|
val f : [ `X of < m : string > ] t -> unit
|}]


(* Polymorphic methods are compatible only if their types are equal. *)

type _ t =
  | A : [`X of < m : 'a. 'a -> int > ] t
  | B : [`X of < m : 'a 'b. 'a -> 'b > ] t
[%%expect.type {|
type _ t =
    A : [ `X of < m : 'a. 'a -> int > ] t
  | B : [ `X of < m : 'a 'b. 'a -> 'b > ] t
|}]
let f : [`X of < m : 'a. 'a -> int > ] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of < m : 'a. 'a -> int > ] t -> unit
|}]


type _ t =
  | A : [`X of < m : 'a. 'a -> 'a > ] t
  | B : [`X of < m : 'a. 'a -> 'a > ] t
[%%expect.type {|
type _ t =
    A : [ `X of < m : 'a. 'a -> 'a > ] t
  | B : [ `X of < m : 'a. 'a -> 'a > ] t
|}]
let f : [`X of < m : 'a. 'a -> 'a > ] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 50-66:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of < m : 'a. 'a -> 'a > ] t -> unit
|}]


type _ t =
  | A : [`X of < m : 'a. 'a -> int > ] t
  | B : [`X of < m : int > ] t
[%%expect.type {|
type _ t =
    A : [ `X of < m : 'a. 'a -> int > ] t
  | B : [ `X of < m : int > ] t
|}]
let f : [`X of < m : 'a. 'a -> int > ] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of < m : 'a. 'a -> int > ] t -> unit
|}]


type _ t =
  | A : [`X of < m : 'a. 'a -> 'a * 'a > ] t
  | B : [`X of < m : 'a 'b. 'a -> 'a * 'b > ] t
[%%expect.type {|
type _ t =
    A : [ `X of < m : 'a. 'a -> 'a * 'a > ] t
  | B : [ `X of < m : 'a 'b. 'a -> 'a * 'b > ] t
|}]
let f : [`X of < m : 'a. 'a -> 'a * 'a > ] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of < m : 'a. 'a -> 'a * 'a > ] t -> unit
|}]


(* Boxes of abstract types. *)

type a
[%%expect.type {|
type a
|}]
type _ t = A : [`X of a box] t | B : [`X of int] t
[%%expect.type {|
type _ t = A : [ `X of a box ] t | B : [ `X of int ] t
|}]
let f : [`X of a box] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of a box ] t -> unit
|}]


type _ t = A : [`X of int] t | B : [`X of a box] t
[%%expect.type {|
type _ t = A : [ `X of int ] t | B : [ `X of a box ] t
|}]
let f : [`X of int] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int ] t -> unit
|}]


(* [string] and [bytes] are considered compatible. *)

type _ t = A : [`X of bytes] t | B : [`X of string] t
[%%expect.type {|
type _ t = A : [ `X of bytes ] t | B : [ `X of string ] t
|}]
let f : [`X of bytes] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 34-50:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of bytes ] t -> unit
|}]


(* Packages with different constraints may be equal. *)

module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
type _ t =
  | A : [`X of (module S)] t
  | B : [`X of (module S with type t = int)] t
[%%expect.type {|
type _ t =
    A : [ `X of (module S) ] t
  | B : [ `X of (module S with type t = int) ] t
|}]
let f : [`X of (module S)] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 39-55:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of (module S) ] t -> unit
|}]


(* Kinds: abstract types with disjoint layouts are incompatible. *)

module K = struct type a : float64 type b : bits64 end
[%%expect.type {|
module K : sig type a : float64 type b : bits64 end
|}]
type (_ : any) t = A : K.a t | B : K.b t
[%%expect.type {|
type (_ : any) t = A : K.a t | B : K.b t
|}]
let f : K.a t -> unit = function A -> ()
[%%expect.type {|
val f : K.a t -> unit
|}]


(* Types from other modules may be equal if their definitions are: the same
   kind of definition, the same constructors or fields with the same names,
   arguments, mutability and modalities, and the same representation. *)

module M = struct
  type r = { x : int }
  type v = V of int | W
  type o = ..
  type ab
  type u = #{ x : string }
  type w = { x : string }
end
[%%expect.type {|
module M :
  sig
    type r = { x : int; }
    type v = V of int | W
    type o = ..
    type ab
    type u = #{ x : string; }
    type w = { x : string; }
  end
|}]
module N = struct
  type r = { x : int }
  type v = V of int | W
  type o = ..
  type u = #{ x : string }
  type w = { x : string } [@@unboxed]
end
[%%expect.type {|
module N :
  sig
    type r = { x : int; }
    type v = V of int | W
    type o = ..
    type u = #{ x : string; }
    type w = { x : string; } [@@unboxed]
  end
|}]
module P = struct
  type r = { y : int }
  type r2 = { mutable x : int }
  type r3 = { x : int; z : int }
  type v = V of string | W
  type v2 = V of int | X
  type v3 = V of { x : int } | W
  type v4 = V : int -> v4 | W
  type v5 = V | W
  type v6 = V of int @@ global | W
  type u = #{ y : string }
end
[%%expect.type {|
module P :
  sig
    type r = { y : int; }
    type r2 = { mutable x : int; }
    type r3 = { x : int; z : int; }
    type v = V of string | W
    type v2 = V of int | X
    type v3 = V of { x : int; } | W
    type v4 = V : int -> v4 | W
    type v5 = V | W
    type v6 = V of int @@ global | W
    type u = #{ y : string; }
  end
|}]
module R = struct
  type r = { x : int } [@@unsafe_allow_any_mode_crossing]
  type r' = { x : int } [@@unsafe_allow_any_mode_crossing]
end
[%%expect.type {|
module R :
  sig
    type r : value non_float = { x : int; }
    [@@unsafe_allow_any_mode_crossing]
    type r' : value non_float = { x : int; }
    [@@unsafe_allow_any_mode_crossing]
  end
|}]


type _ t = A : [`X of M.r] t | B : [`X of N.r] t
[%%expect.type {|
type _ t = A : [ `X of M.r ] t | B : [ `X of N.r ] t
|}]
let f : [`X of M.r] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 32-48:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of M.r ] t -> unit
|}]

type _ t = A : [`X of M.r] t | B : [`X of P.r] t
[%%expect.type {|
type _ t = A : [ `X of M.r ] t | B : [ `X of P.r ] t
|}]
let f : [`X of M.r] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.r ] t -> unit
|}]

type _ t = A : [`X of M.r] t | B : [`X of P.r2] t
[%%expect.type {|
type _ t = A : [ `X of M.r ] t | B : [ `X of P.r2 ] t
|}]
let f : [`X of M.r] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.r ] t -> unit
|}]

type _ t = A : [`X of M.r] t | B : [`X of P.r3] t
[%%expect.type {|
type _ t = A : [ `X of M.r ] t | B : [ `X of P.r3 ] t
|}]
let f : [`X of M.r] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.r ] t -> unit
|}]

type _ t = A : [`X of M.v] t | B : [`X of N.v] t
[%%expect.type {|
type _ t = A : [ `X of M.v ] t | B : [ `X of N.v ] t
|}]
let f : [`X of M.v] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 32-48:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of M.v ] t -> unit
|}]

type _ t = A : [`X of M.v] t | B : [`X of P.v] t
[%%expect.type {|
type _ t = A : [ `X of M.v ] t | B : [ `X of P.v ] t
|}]
let f : [`X of M.v] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.v ] t -> unit
|}]

type _ t = A : [`X of M.v] t | B : [`X of P.v2] t
[%%expect.type {|
type _ t = A : [ `X of M.v ] t | B : [ `X of P.v2 ] t
|}]
let f : [`X of M.v] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.v ] t -> unit
|}]

type _ t = A : [`X of M.v] t | B : [`X of P.v3] t
[%%expect.type {|
type _ t = A : [ `X of M.v ] t | B : [ `X of P.v3 ] t
|}]
let f : [`X of M.v] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.v ] t -> unit
|}]

type _ t = A : [`X of M.v] t | B : [`X of P.v4] t
[%%expect.type {|
type _ t = A : [ `X of M.v ] t | B : [ `X of P.v4 ] t
|}]
let f : [`X of M.v] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.v ] t -> unit
|}]

type _ t = A : [`X of M.v] t | B : [`X of P.v5] t
[%%expect.type {|
type _ t = A : [ `X of M.v ] t | B : [ `X of P.v5 ] t
|}]
let f : [`X of M.v] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.v ] t -> unit
|}]

type _ t = A : [`X of P.v5] t | B : [`X of M.v] t
[%%expect.type {|
type _ t = A : [ `X of P.v5 ] t | B : [ `X of M.v ] t
|}]
let f : [`X of P.v5] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of P.v5 ] t -> unit
|}]

type _ t = A : [`X of M.v] t | B : [`X of P.v6] t
[%%expect.type {|
type _ t = A : [ `X of M.v ] t | B : [ `X of P.v6 ] t
|}]
let f : [`X of M.v] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.v ] t -> unit
|}]

type _ t = A : [`X of M.o] t | B : [`X of N.o] t
[%%expect.type {|
type _ t = A : [ `X of M.o ] t | B : [ `X of N.o ] t
|}]
let f : [`X of M.o] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 32-48:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of M.o ] t -> unit
|}]

type _ t = A : [`X of M.u] t | B : [`X of N.u] t
[%%expect.type {|
type _ t = A : [ `X of M.u ] t | B : [ `X of N.u ] t
|}]
let f : [`X of M.u] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 32-48:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of M.u ] t -> unit
|}]

type _ t = A : [`X of M.u] t | B : [`X of P.u] t
[%%expect.type {|
type _ t = A : [ `X of M.u ] t | B : [ `X of P.u ] t
|}]
let f : [`X of M.u] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.u ] t -> unit
|}]

type _ t = A : [`X of M.w] t | B : [`X of N.w] t
[%%expect.type {|
type _ t = A : [ `X of M.w ] t | B : [ `X of N.w ] t
|}]
let f : [`X of M.w] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.w ] t -> unit
|}]

type _ t = A : [`X of M.r] t | B : [`X of N.v] t
[%%expect.type {|
type _ t = A : [ `X of M.r ] t | B : [ `X of N.v ] t
|}]
let f : [`X of M.r] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.r ] t -> unit
|}]

type _ t = A : [`X of M.ab] t | B : [`X of N.v] t
[%%expect.type {|
type _ t = A : [ `X of M.ab ] t | B : [ `X of N.v ] t
|}]
let f : [`X of M.ab] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 33-49:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of M.ab ] t -> unit
|}]

type _ t = A : [`X of N.v] t | B : [`X of M.ab] t
[%%expect.type {|
type _ t = A : [ `X of N.v ] t | B : [ `X of M.ab ] t
|}]
let f : [`X of N.v] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 32-48:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of N.v ] t -> unit
|}]


(* [@@unsafe_allow_any_mode_crossing] is part of the definition. *)

type _ t = A : [`X of M.r] t | B : [`X of R.r] t
[%%expect.type {|
type _ t = A : [ `X of M.r ] t | B : [ `X of R.r ] t
|}]
let f : [`X of M.r] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M.r ] t -> unit
|}]

type _ t = A : [`X of R.r] t | B : [`X of M.r] t
[%%expect.type {|
type _ t = A : [ `X of R.r ] t | B : [ `X of M.r ] t
|}]
let f : [`X of R.r] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of R.r ] t -> unit
|}]

type _ t = A : [`X of R.r] t | B : [`X of R.r'] t
[%%expect.type {|
type _ t = A : [ `X of R.r ] t | B : [ `X of R.r' ] t
|}]
let f : [`X of R.r] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 32-48:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of R.r ] t -> unit
|}]


(* More definitions from other modules. *)

module M2 = struct
  type a : float64
  type b : bits64
  type v = V of int | W
  type v2 = V of int @@ global | W
  type v3 = V of int | W of int
  type v4 = V of int * int | W
  type v5 = V | W | X
  type u = #{ x : string }
  type w = { x : string }
end
[%%expect.type {|
module M2 :
  sig
    type a : float64
    type b : bits64
    type v = V of int | W
    type v2 = V of int @@ global | W
    type v3 = V of int | W of int
    type v4 = V of int * int | W
    type v5 = V | W | X
    type u = #{ x : string; }
    type w = { x : string; }
  end
|}]
module N2 = struct
  type v = V of int @@ global | W
  type v3 = V of { x : int } | W of int
  type v4 = V of int | W
  type v5 = V | W
  type u = #{ x : string }
  type u2 = #{ y : string }
  type w = { x : string } [@@unboxed]
end
[%%expect.type {|
module N2 :
  sig
    type v = V of int @@ global | W
    type v3 = V of { x : int; } | W of int
    type v4 = V of int | W
    type v5 = V | W
    type u = #{ x : string; }
    type u2 = #{ y : string; }
    type w = { x : string; } [@@unboxed]
  end
|}]

type (_ : any) t = A : M2.a t | B : M2.b t
[%%expect.type {|
type (_ : any) t = A : M2.a t | B : M2.b t
|}]
let f : M2.a t -> unit = function A -> ()
[%%expect.type {|
val f : M2.a t -> unit
|}]

type _ t = A : [`X of M2.v] t | B : [`X of N2.v] t
[%%expect.type {|
type _ t = A : [ `X of M2.v ] t | B : [ `X of N2.v ] t
|}]
let f : [`X of M2.v] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M2.v ] t -> unit
|}]

type _ t = A : [`X of M2.v2] t | B : [`X of N2.v] t
[%%expect.type {|
type _ t = A : [ `X of M2.v2 ] t | B : [ `X of N2.v ] t
|}]
let f : [`X of M2.v2] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 34-50:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of M2.v2 ] t -> unit
|}]

type _ t = A : [`X of M2.v3] t | B : [`X of N2.v3] t
[%%expect.type {|
type _ t = A : [ `X of M2.v3 ] t | B : [ `X of N2.v3 ] t
|}]
let f : [`X of M2.v3] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M2.v3 ] t -> unit
|}]

type _ t = A : [`X of M2.v4] t | B : [`X of N2.v4] t
[%%expect.type {|
type _ t = A : [ `X of M2.v4 ] t | B : [ `X of N2.v4 ] t
|}]
let f : [`X of M2.v4] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M2.v4 ] t -> unit
|}]

type _ t = A : [`X of M2.v5] t | B : [`X of N2.v5] t
[%%expect.type {|
type _ t = A : [ `X of M2.v5 ] t | B : [ `X of N2.v5 ] t
|}]
let f : [`X of M2.v5] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M2.v5 ] t -> unit
|}]

type _ t = A : [`X of N2.v5] t | B : [`X of M2.v5] t
[%%expect.type {|
type _ t = A : [ `X of N2.v5 ] t | B : [ `X of M2.v5 ] t
|}]
let f : [`X of N2.v5] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of N2.v5 ] t -> unit
|}]

type _ t = A : [`X of M2.u] t | B : [`X of N2.u] t
[%%expect.type {|
type _ t = A : [ `X of M2.u ] t | B : [ `X of N2.u ] t
|}]
let f : [`X of M2.u] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 33-49:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of M2.u ] t -> unit
|}]

type _ t = A : [`X of M2.u] t | B : [`X of N2.u2] t
[%%expect.type {|
type _ t = A : [ `X of M2.u ] t | B : [ `X of N2.u2 ] t
|}]
let f : [`X of M2.u] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M2.u ] t -> unit
|}]

type _ t = A : [`X of M2.w] t | B : [`X of N2.w] t
[%%expect.type {|
type _ t = A : [ `X of M2.w ] t | B : [ `X of N2.w ] t
|}]
let f : [`X of M2.w] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of M2.w ] t -> unit
|}]


(* Arguments of a type constructor are compared if it is injective. *)

type _ t = A : [`X of int ref] t | B : [`X of string ref] t
[%%expect.type {|
type _ t = A : [ `X of int ref ] t | B : [ `X of string ref ] t
|}]
let f : [`X of int ref] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int ref ] t -> unit
|}]


(* A box of a type variable may be a boxed type. *)

type _ t = A : [`X of float# box] t | B : [`X of 'a box] t
[%%expect.type {|
type _ t = A : [ `X of float ] t | B : [ `X of 'a box ] t
|}]
let f : [`X of float# box] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of float ] t -> unit
|}]

type _ t = A : [`X of string] t | B : [`X of 'a box] t
[%%expect.type {|
type _ t = A : [ `X of string ] t | B : [ `X of 'a box ] t
|}]
let f : [`X of string] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of string ] t -> unit
|}]

type _ t = A : [`X of int * int] t | B : [`X of 'a box] t
[%%expect.type {|
type _ t = A : [ `X of int * int ] t | B : [ `X of 'a box ] t
|}]
let f : [`X of int * int] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int * int ] t -> unit
|}]

type _ t = A : [`X of 'a box] t | B : [`X of int * int] t
[%%expect.type {|
type _ t = A : [ `X of 'a box ] t | B : [ `X of int * int ] t
|}]
let f : [`X of 'a box] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of 'a box ] t -> unit
|}]


(* Equations between packages and objects. *)

type (_, _) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]
let f (type a)
    (x : ((module S with type t = a), (module S with type t = int)) eq) =
  match x with Refl -> ()
[%%expect.type {|
val f :
  ((module S with type t = 'a), (module S with type t = int)) eq -> unit
|}]

module type T = sig type t end
[%%expect.type {|
module type T = sig type t end
|}]
let f (type a)
    (x : ((module S with type t = a), (module T with type t = int)) eq) =
  match x with Refl -> ()
[%%expect.type {|
val f :
  ((module S with type t = 'a), (module T with type t = int)) eq -> unit
|}]

let f (type a b) (x : (< m : a; .. >, < m : b; n : int >) eq) =
  match x with Refl -> ()
[%%expect.type {|
val f : (< m : 'a; n : int >, < m : 'b; n : int >) eq -> unit
|}]

let f (type a) (x : (a, int -> int) eq) (y : (a, ?l:int -> int) eq) =
  match x, y with Refl, Refl -> ()
[%%expect.error {|
File "_", line 1, characters 24-28:
Error: This pattern matches values of type (a, a) eq
       but a pattern was expected which matches values of type
         (a, ?l:int -> int) eq
       Type a = int -> int is not compatible with type ?l:int -> int
       The first argument is labeled ?l,
       but an unlabeled argument was expected
|}]

let f (type a) (x : (a, [`A of int | `B]) eq) (y : (a, [`A | `B]) eq) =
  match x, y with Refl, Refl -> ()
[%%expect.error {|
File "_", line 1, characters 24-28:
Error: This pattern matches values of type (a, a) eq
       but a pattern was expected which matches values of type
         (a, [ `A | `B ]) eq
       Type a = [ `A of int | `B ] is not compatible with type [ `A | `B ]
|}]

let f (type a) (x : ([< `A of a | `B ], [< `A of int | `C]) eq) =
  match x with Refl -> ()
[%%expect.type {|
val f : ([< `A of 'a & int ] as 'b, 'b) eq -> unit
|}]


(* Reifying the row variable of a variant in an equation outside its scope. *)
let f (type a) (x : ([`A of a], [< `A of int & string]) eq) =
  match x with Refl -> ()
[%%expect.error {|
File "_", line 1, characters 15-19:
Error: This pattern matches values of type ([ `A of a ], [ `A of a ]) eq
       but a pattern was expected which matches values of type
         ([ `A of a ], [< `A of int & string ]) eq
       The type constructor $0 would escape its scope
|}]


(* Boxes are compared by their contents. *)

type _ t = A : [`X of int box] t | B : [`X of string box] t
[%%expect.type {|
type _ t = A : [ `X of int box ] t | B : [ `X of string box ] t
|}]
let f : [`X of int box] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int box ] t -> unit
|}]


(* A univar bound outside a recursive polymorphic method escapes when the
   method is unfolded. *)

type _ t =
  | A : [`X of < m : 'b. 'b * < m : 'c. 'b * 'c > > ] t
  | B : [`X of < m : 'a. 'a * 'foo > as 'foo] t
[%%expect.type {|
type _ t =
    A : [ `X of < m : 'b. 'b * < m : 'c. 'b * 'c > > ] t
  | B : [ `X of < m : 'a. 'a * 'd > as 'd ] t
|}]
let f : [`X of < m : 'b. 'b * < m : 'c. 'b * 'c > > ] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of < m : 'b. 'b * < m : 'c. 'b * 'c > > ] t -> unit
|}]


(* More definitions from other modules: inline records, arities, and
   constructors with arguments of kind [any], whose representation is
   undetermined. *)

module Q = struct
  type v3 = V of { x : int } | W
  type 'x vd = V of 'x | W
  type 'x ve = V of { x : 'x } | W
  type ('a : any) va = V of 'a | W
  type ('a : any) vc = V of 'a * 'a | W
  type 'a r1 = { x : int }
  type o1 = ..
  type ('a, 'b) o2 = ..
end
[%%expect.type {|
module Q :
  sig
    type v3 = V of { x : int; } | W
    type 'x vd = V of 'x | W
    type 'x ve = V of { x : 'x; } | W
    type ('a : any) va = V of 'a | W
    type ('a : any) vc = V of 'a * 'a | W
    type 'a r1 = { x : int; }
    type o1 = ..
    type ('a, 'b) o2 = ..
  end
|}]
module P = struct
  type v3 = V of { x : int } | W
  type ('a, 'b) r2 = { x : int }
end
[%%expect.type {|
module P :
  sig type v3 = V of { x : int; } | W type ('a, 'b) r2 = { x : int; } end
|}]


type _ t = A : [`X of Q.v3] t | B : [`X of P.v3] t
[%%expect.type {|
type _ t = A : [ `X of Q.v3 ] t | B : [ `X of P.v3 ] t
|}]
let f : [`X of Q.v3] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 33-49:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]
[%%expect.type {|
val f : [ `X of Q.v3 ] t -> unit
|}]

type _ t = A : [`X of int Q.vd] t | B : [`X of int Q.ve] t
[%%expect.type {|
type _ t = A : [ `X of int Q.vd ] t | B : [ `X of int Q.ve ] t
|}]
let f : [`X of int Q.vd] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int Q.vd ] t -> unit
|}]

type _ t = A : [`X of int Q.va] t | B : [`X of int Q.vc] t
[%%expect.type {|
type _ t = A : [ `X of int Q.va ] t | B : [ `X of int Q.vc ] t
|}]
let f : [`X of int Q.va] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int Q.va ] t -> unit
|}]

type _ t = A : [`X of int Q.vc] t | B : [`X of int Q.va] t
[%%expect.type {|
type _ t = A : [ `X of int Q.vc ] t | B : [ `X of int Q.va ] t
|}]
let f : [`X of int Q.vc] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int Q.vc ] t -> unit
|}]

type _ t = A : [`X of int Q.r1] t | B : [`X of (int, int) P.r2] t
[%%expect.type {|
type _ t = A : [ `X of int Q.r1 ] t | B : [ `X of (int, int) P.r2 ] t
|}]
let f : [`X of int Q.r1] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int Q.r1 ] t -> unit
|}]

type _ t = A : [`X of Q.o1] t | B : [`X of (int, int) Q.o2] t
[%%expect.type {|
type _ t = A : [ `X of Q.o1 ] t | B : [ `X of (int, int) Q.o2 ] t
|}]
let f : [`X of Q.o1] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of Q.o1 ] t -> unit
|}]


(* TEST
 {
   oxpect;
 }{
   flags = "-no-ikinds";
   oxpect;
 }
*)

(* Tests for the [addressable] kind operator applied to abstract kinds. The
   operator cannot be pushed into an unexpanded kind path, so it is recorded
   on the kind constructor and applied when the path is expanded or
   substituted. *)

kind_ k

type t : k addressable
[%%expect.type {|
type t : k addressable
|}]

(* The operator is idempotent, so a second application is redundant *)
type t2 : k addressable addressable
[%%expect.warn {|
File "_", line 1, characters 24-35:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind k addressable.
|}]
[%%expect.type {|
type t2 : k addressable
|}]

(* [k addressable <= any addressable] for any abstract [k]... *)
type ('a : any addressable) req

type ok = t req
[%%expect.type {|
type ok = t req
|}]

(* ...but a plain [k] is of unknown addressability *)
type tk : k

type bad = tk req
[%%expect.error {|
File "_", line 1, characters 11-13:
Error: This type tk should be an instance of type ('a : any addressable)
       The kind of tk is k
         because of the definition of tk at file "<phrase_5>", line 1, characters 0-11.
       But the kind of tk must be a subkind of any addressable
         because of the definition of req at file "<phrase_3>", line 1, characters 0-31.
|}]
[%%expect.type {|
|}]

(* The intersection of [k addressable] and [any addressable] is [k addressable]
*)
type ('a : k addressable) refined = 'a req
[%%expect.type {|
type ('a : k addressable) refined = 'a req
|}]

(* Scannable axes and addressability commute in intersections: the annotation
   contributes addressability, and the bound a scannable axis... *)
type ('a : any non_null) req_nn

type ('a : k addressable) refined_nn = 'a req_nn
[%%expect.warn {|
File "_", line 1, characters 6-24:
Warning 181 [imprecise-kind-annotation]: The type variable `'a'
  was annotated with kind `k addressable'
  but was inferred to have kind `k non_null addressable'.
|}]
[%%expect.type {|
type ('a : k non_null addressable) refined_nn = 'a req_nn
|}]

(* ...or the annotation contributes addressability and one axis, and the
   bound another axis *)
type ('a : any non_pointer) req_np

type ('a : k addressable non_null) refined_np = 'a req_np
[%%expect.warn {|
File "_", line 1, characters 6-33:
Warning 181 [imprecise-kind-annotation]: The type variable `'a'
  was annotated with kind `k non_null addressable'
  but was inferred to have kind `k non_pointer non_null addressable'.
|}]
[%%expect.type {|
type ('a : k non_pointer non_null addressable) refined_np = 'a req_np
|}]

type ('a : k non_null) bad_refined = 'a req
[%%expect.error {|
File "_", line 1, characters 37-39:
Error: This type ('a : k non_null) should be an instance of type
         ('b : any addressable)
       The layout of 'a is the abstract kind k
         because of the annotation on 'a in the declaration of the type
                                      bad_refined.
       But the layout of 'a must overlap with any addressable
         because of the definition of req at file "<phrase_3>", line 1, characters 0-31.
|}]
[%%expect.type {|
|}]

(* The same commutation for subkinding *)
module M : sig
  type t : any non_null addressable
end = struct
  type t : k addressable non_null
end
[%%expect.type {|
module M : sig type t : any non_null addressable end
|}]

(* ...whereas [k addressable]'s nullability is unknown *)
module M : sig
  type t : any non_null addressable
end = struct
  type t : k addressable
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t : k addressable end
       is not included in
         sig type t : any non_null addressable end
       Type declarations do not match:
         type t : k addressable
       is not included in
         type t : any non_null addressable
       The kind of the first is k addressable
         because of the definition of t at file "<phrase_14>", line 3, characters 2-24.
       But the kind of the first must be a subkind of 
           any non_null addressable
         because of the definition of t at file "<phrase_14>", line 1, characters 2-35.
       File "<phrase_14>", line 1, characters 2-35: Expected declaration
       File "<phrase_14>", line 3, characters 2-24: Actual declaration
|}]
[%%expect.type {|
|}]

type ('a : k) not_refined = 'a req
[%%expect.error {|
File "_", line 1, characters 28-30:
Error: This type ('a : k) should be an instance of type
         ('b : any addressable)
       The layout of 'a is the abstract kind k
         because of the annotation on 'a in the declaration of the type
                                      not_refined.
       But the layout of 'a must overlap with any addressable
         because of the definition of req at file "<phrase_3>", line 1, characters 0-31.
|}]
[%%expect.type {|
|}]

(* [k addressable] and [k] are incomparable for an abstract [k] *)
module M : sig
  type t : k addressable
end = struct
  type t : k
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t : k end
       is not included in
         sig type t : k addressable end
       Type declarations do not match:
         type t : k
       is not included in
         type t : k addressable
       The kind of the first is k
         because of the definition of t at file "<phrase_16>", line 3, characters 2-12.
       But the kind of the first must be a subkind of k addressable
         because of the definition of t at file "<phrase_16>", line 1, characters 2-24.
       File "<phrase_16>", line 1, characters 2-24: Expected declaration
       File "<phrase_16>", line 3, characters 2-12: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type t : k
end = struct
  type t : k addressable
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t : k addressable end
       is not included in
         sig type t : k end
       Type declarations do not match:
         type t : k addressable
       is not included in
         type t : k
       The kind of the first is k addressable
         because of the definition of t at file "<phrase_17>", line 3, characters 2-24.
       But the kind of the first must be a subkind of k
         because of the definition of t at file "<phrase_17>", line 1, characters 2-12.
       File "<phrase_17>", line 1, characters 2-12: Expected declaration
       File "<phrase_17>", line 3, characters 2-24: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type t : k addressable
end = struct
  type t : k addressable
end
[%%expect.type {|
module M : sig type t : k addressable end
|}]

(* Kind aliases of made-addressable abstract kinds *)
kind_ ka = k addressable

type t' : ka

module M : sig
  type t : k addressable
end = struct
  type t : ka
end
[%%expect.type {|
module M : sig type t : k addressable end
|}]

(* The pending operator is applied when the kind is substituted. [bits64] is
   addressable, so [k addressable] becomes just [bits64]... *)
module type S = sig
  kind_ k

  type t : k addressable

  val mk : unit -> t
end

module M64 : S with kind_ k = bits64 = struct
  kind_ k = bits64

  type t = int64_u

  let mk () = #0L
end

let use () = M64.mk ()
[%%expect.type {|
val use : unit -> M64.t
|}]

(* ...whereas [bits8] is not, so [k addressable] becomes [bits8 addressable],
   which [int8#]'s kind [bits8] does not satisfy *)
module Bad : S with kind_ k = bits8 = struct
  kind_ k = bits8

  type t = int8#

  let mk () = assert false
end
[%%expect.error {|
File "_", lines 1-6, characters 38-3:
Error: Signature mismatch:
       Modules do not match:
         sig kind_ k = bits8 type t = int8# val mk : unit -> 'a end
       is not included in
         sig
           kind_ k = bits8
           type t : bits8 addressable
           val mk : unit -> t
         end
       Type declarations do not match:
         type t = int8#
       is not included in
         type t : bits8 addressable
       The layout of the first is bits8
         because it is the unboxed version of the primitive type int8.
       But the layout of the first must be a sublayout of bits8 addressable
         because of the definition of t at file "<phrase_22>", line 3, characters 2-24.
       File "<phrase_22>", line 3, characters 2-24: Expected declaration
       File "<phrase_25>", line 3, characters 2-16: Actual declaration
|}]
[%%expect.type {|
|}]

module type T = sig
  kind_ k

  type t : k addressable
end

module Ok8 : T with kind_ k = bits8 = struct
  kind_ k = bits8

  type t : bits8 addressable
end
[%%expect.type {|
module Ok8 : sig kind_ k = bits8 type t : bits8 addressable end
|}]

(* The pending operator is also applied when the kind alias is expanded *)
kind_ kv = value

type t : kv addressable [@@warning "-183"]

let f (x : t) (y : t) = x == y
[%%expect.type {|
val f : t -> (t -> bool) @ local
|}]

kind_ k8 = bits8

type t8 : k8 addressable

let f (x : t8) = x
[%%expect.type {|
val f : t8 -> t8
|}]

(* Functor application *)

module type Sk = sig
  type t : k
end

module type Ska = sig
  type t : k addressable
end

module F (_ : Sk) : Ska = struct
  type t : k addressable
end

module M0 = struct
  type t : k
end

module M1 = F (M0)
[%%expect.type {|
module M1 : sig type t = F(M0).t end
|}]

(* F cannot be applied twice: its result's kind [k addressable] is not a
   subkind of the argument's [k]... *)
module Bad = F (M1)
[%%expect.error {|
File "_", line 1, characters 13-19:
Error: Modules do not match: sig type t = F(M0).t end is not included in 
       Sk
     Type declarations do not match:
       type t = F(M0).t
     is not included in
       type t : k
     The kind of the first is k addressable
       because of the definition of t at file "<phrase_35>", line 1, characters 2-24.
     But the kind of the first must be a subkind of k
       because of the definition of t at file "<phrase_34>", line 1, characters 2-12.
     File "<phrase_34>", line 1, characters 2-12: Expected declaration
     File "<phrase_35>", line 1, characters 2-24: Actual declaration
|}]
[%%expect.type {|
|}]

(* A functor that wraps its argument's kind in [addressable] can be
   iterated *)
module Wrap (M : sig
    kind_ k

    type t : k
  end) =
struct
  kind_ k = M.k addressable

  type t : k
end

module M0 = struct
  kind_ k

  type t : k
end

module M1 = Wrap (M0)
module M2 = Wrap (M1)
[%%expect.type {|
module M2 : sig kind_ k = M1.k addressable type t = Wrap(M1).t end
|}]

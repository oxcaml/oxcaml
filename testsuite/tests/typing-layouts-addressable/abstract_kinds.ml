(* TEST
 {
   expect;
 }{
   flags = "-no-ikinds";
   expect;
 }
*)

(* Tests for the [addressable] kind operator applied to abstract kinds. The
   operator cannot be pushed into an unexpanded kind path, so it is recorded
   on the kind constructor and applied when the path is expanded or
   substituted. *)

kind_ k

type t : k addressable
[%%expect{|
kind_ k
type t : k addressable
|}]

(* The operator is idempotent, so a second application is redundant *)
type t2 : k addressable addressable
[%%expect{|
Line 1, characters 24-35:
1 | type t2 : k addressable addressable
                            ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "k addressable".

type t2 : k addressable
|}]

(* [k addressable <= any addressable] for any abstract [k]... *)
type ('a : any addressable) req

type ok = t req
[%%expect{|
type ('a : any addressable) req
type ok = t req
|}]

(* ...but a plain [k] is of unknown addressability *)
type tk : k

type bad = tk req
[%%expect{|
type tk : k
Line 3, characters 11-13:
3 | type bad = tk req
               ^^
Error: This type "tk" should be an instance of type "('a : any addressable)"
       The kind of tk is k
         because of the definition of tk at line 1, characters 0-11.
       But the kind of tk must be a subkind of any addressable
         because of the definition of req at line 1, characters 0-31.
|}]

(* The intersection of [k addressable] and [any addressable] is [k addressable]
*)
type ('a : k addressable) refined = 'a req
[%%expect{|
type ('a : k addressable) refined = 'a req
|}]

(* Scannable axes and addressability commute in intersections: the annotation
   contributes addressability, and the bound a scannable axis... *)
type ('a : any non_null) req_nn

type ('a : k addressable) refined_nn = 'a req_nn
[%%expect{|
type ('a : any non_null) req_nn
Line 3, characters 6-24:
3 | type ('a : k addressable) refined_nn = 'a req_nn
          ^^^^^^^^^^^^^^^^^^
Warning 181 [imprecise-kind-annotation]: The type variable `'a'
  was annotated with kind `k addressable'
  but was inferred to have kind `k non_null addressable'.

type ('a : k non_null addressable) refined_nn = 'a req_nn
|}]

(* ...or the annotation contributes addressability and one axis, and the
   bound another axis *)
type ('a : any non_pointer) req_np

type ('a : k addressable non_null) refined_np = 'a req_np
[%%expect{|
type ('a : any non_pointer) req_np
Line 3, characters 6-33:
3 | type ('a : k addressable non_null) refined_np = 'a req_np
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 181 [imprecise-kind-annotation]: The type variable `'a'
  was annotated with kind `k non_null addressable'
  but was inferred to have kind `k non_pointer non_null addressable'.

type ('a : k non_pointer non_null addressable) refined_np = 'a req_np
|}]

type ('a : k non_null) bad_refined = 'a req
[%%expect{|
Line 1, characters 37-39:
1 | type ('a : k non_null) bad_refined = 'a req
                                         ^^
Error: This type "('a : k non_null)" should be an instance of type
         "('b : any addressable)"
       The layout of 'a is the abstract kind k
         because of the annotation on 'a in the declaration of the type
                                      bad_refined.
       But the layout of 'a must overlap with any addressable
         because of the definition of req at line 1, characters 0-31.
|}]

(* The same commutation for subkinding *)
module M : sig
  type t : any non_null addressable
end = struct
  type t : k addressable non_null
end
[%%expect{|
module M : sig type t : any non_null addressable end
|}]

(* ...whereas [k addressable]'s nullability is unknown *)
module M : sig
  type t : any non_null addressable
end = struct
  type t : k addressable
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : k addressable
5 | end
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
         because of the definition of t at line 4, characters 2-24.
       But the kind of the first must be a subkind of
           any non_null addressable
         because of the definition of t at line 2, characters 2-35.
|}]

type ('a : k) not_refined = 'a req
[%%expect{|
Line 1, characters 28-30:
1 | type ('a : k) not_refined = 'a req
                                ^^
Error: This type "('a : k)" should be an instance of type
         "('b : any addressable)"
       The layout of 'a is the abstract kind k
         because of the annotation on 'a in the declaration of the type
                                      not_refined.
       But the layout of 'a must overlap with any addressable
         because of the definition of req at line 1, characters 0-31.
|}]

(* [k addressable] and [k] are incomparable for an abstract [k] *)
module M : sig
  type t : k addressable
end = struct
  type t : k
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : k
5 | end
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
         because of the definition of t at line 4, characters 2-12.
       But the kind of the first must be a subkind of k addressable
         because of the definition of t at line 2, characters 2-24.
|}]

module M : sig
  type t : k
end = struct
  type t : k addressable
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : k addressable
5 | end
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
         because of the definition of t at line 4, characters 2-24.
       But the kind of the first must be a subkind of k
         because of the definition of t at line 2, characters 2-12.
|}]

module M : sig
  type t : k addressable
end = struct
  type t : k addressable
end
[%%expect{|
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
[%%expect{|
kind_ ka = k addressable
type t' : k addressable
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
[%%expect{|
module type S = sig kind_ k type t : k addressable val mk : unit -> t end
module M64 : sig kind_ k = bits64 type t : bits64 val mk : unit -> t end
val use : unit -> M64.t = <fun>
|}]

(* ...whereas [bits8] is not, so [k addressable] becomes [bits8 addressable],
   which [int8#]'s kind [bits8] does not satisfy *)
module Bad : S with kind_ k = bits8 = struct
  kind_ k = bits8

  type t = int8#

  let mk () = assert false
end
[%%expect{|
Lines 1-7, characters 38-3:
1 | ......................................struct
2 |   kind_ k = bits8
3 |
4 |   type t = int8#
5 |
6 |   let mk () = assert false
7 | end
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
         because of the definition of t at line 4, characters 2-24.
|}]

module type T = sig
  kind_ k

  type t : k addressable
end

module Ok8 : T with kind_ k = bits8 = struct
  kind_ k = bits8

  type t : bits8 addressable
end
[%%expect{|
module type T = sig kind_ k type t : k addressable end
module Ok8 : sig kind_ k = bits8 type t : bits8 addressable end
|}]

(* The pending operator is also applied when the kind alias is expanded *)
kind_ kv = value

type t : kv addressable [@@warning "-183"]

let f (x : t) (y : t) = x == y
[%%expect{|
kind_ kv = value
type t
val f : t -> t -> bool = <fun>
|}]

kind_ k8 = bits8

type t8 : k8 addressable

let f (x : t8) = x
[%%expect{|
kind_ k8 = bits8
type t8 : bits8 addressable
val f : t8 -> t8 = <fun>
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
[%%expect{|
module type Sk = sig type t : k end
module type Ska = sig type t : k addressable end
module F : Sk -> Ska
module M0 : sig type t : k end
module M1 : sig type t = F(M0).t end
|}]

(* F cannot be applied twice: its result's kind [k addressable] is not a
   subkind of the argument's [k]... *)
module Bad = F (M1)
[%%expect{|
Line 1, characters 13-19:
1 | module Bad = F (M1)
                 ^^^^^^
Error: Modules do not match: sig type t = F(M0).t end is not included in
       Sk
     Type declarations do not match:
       type t = F(M0).t
     is not included in
       type t : k
     The kind of the first is k addressable
       because of the definition of t at line 6, characters 2-24.
     But the kind of the first must be a subkind of k
       because of the definition of t at line 2, characters 2-12.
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
[%%expect{|
module Wrap :
  functor (M : sig kind_ k type t : k end) ->
    sig kind_ k = M.k addressable type t : M.k addressable end
module M0 : sig kind_ k type t : k end
module M1 : sig kind_ k = M0.k addressable type t = Wrap(M0).t end
module M2 : sig kind_ k = M1.k addressable type t = Wrap(M1).t end
|}]

(**** Unboxed records with fields of abstract kind ****)

(* A singleton unboxed record makes its field addressable *)
type tk : k

type r = #{ a : tk }

type ok = r req
[%%expect{|
type tk : k
type r = #{ a : tk; }
type ok = r req
|}]

module M : sig
  type t : k addressable
end = struct
  type t = #{ a : tk }
end
[%%expect{|
module M : sig type t : k addressable end
|}]

module M : sig
  type t : k
end = struct
  type t = #{ a : tk }
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = #{ a : tk }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = #{ a : tk; } end
       is not included in
         sig type t : k end
       Type declarations do not match:
         type t = #{ a : tk; }
       is not included in
         type t : k
       The kind of the first is
           k addressable
             mod global many stateless immutable dynamic external_
             with tk
         because it is the expansion of a type abbreviation.
       But the kind of the first must be a subkind of k
         because of the definition of t at line 2, characters 2-12.
|}]

type ('a : k) p = #{ a : 'a }

type ('a : k addressable) req_ka

type ('a : k) req_k

type ('a : k) ok = 'a p req_ka
[%%expect{|
type ('a : k) p = #{ a : 'a; }
type ('a : k addressable) req_ka
type ('a : k) req_k
type ('a : k) ok = 'a p req_ka
|}]

type ('a : k) bad = 'a p req_k
[%%expect{|
Line 1, characters 20-24:
1 | type ('a : k) bad = 'a p req_k
                        ^^^^
Error: This type "'a p" should be an instance of type "('b : k)"
       The kind of 'a p is k addressable
         because of the definition of p at line 1, characters 0-29.
       But the kind of 'a p must be a subkind of k
         because of the definition of req_k at line 5, characters 0-19.
|}]

(* It is not made addressable under [inherit] *)
type ri = #{ inherit a : tk }

module M : sig
  type t : k
end = struct
  type t = #{ inherit a : tk }
end
[%%expect{|
type ri = #{ inherit a : tk; }
module M : sig type t : k end
|}]

type bad = ri req
[%%expect{|
Line 1, characters 11-13:
1 | type bad = ri req
               ^^
Error: This type "ri" should be an instance of type "('a : any addressable)"
       The kind of ri is k
         because of the definition of ri at line 1, characters 0-29.
       But the kind of ri must be a subkind of any addressable
         because of the definition of req at line 1, characters 0-31.
|}]

(* ...also when its type is a parameter *)
type ('a : k) pi = #{ inherit a : 'a }

type ('a : k) ok = 'a pi req_k
[%%expect{|
type ('a : k) pi = #{ inherit a : 'a; }
type ('a : k) ok = 'a pi req_k
|}]

type ('a : k) bad = 'a pi req_ka
[%%expect{|
Line 1, characters 20-25:
1 | type ('a : k) bad = 'a pi req_ka
                        ^^^^^
Error: This type "'a pi" should be an instance of type "('b : k addressable)"
       The kind of 'a pi is any mod everything mod dynamic with 'a
         because of the definition of pi at line 1, characters 0-38.
       But the kind of 'a pi must be a subkind of k addressable
         because of the definition of req_ka at line 3, characters 0-32.
|}]
(* CR layouts: The error above reports the approximate kind of the declaration
   of [pi]. It would read better with [k], as for [ri]. *)

(* A field is made addressable through an [inherit] record in it... *)
type ('a : k) ppi = #{ a : 'a pi }

type ('a : k) ok = 'a ppi req_ka
[%%expect{|
type ('a : k) ppi = #{ a : 'a pi; }
type ('a : k) ok = 'a ppi req_ka
|}]

type ('a : k) bad = 'a ppi req_k
[%%expect{|
Line 1, characters 20-26:
1 | type ('a : k) bad = 'a ppi req_k
                        ^^^^^^
Error: This type "'a ppi" should be an instance of type "('b : k)"
       The kind of 'a ppi is k addressable
         because of the definition of ppi at line 1, characters 0-34.
       But the kind of 'a ppi must be a subkind of k
         because of the definition of req_k at line 5, characters 0-19.
|}]

(* ...and through an [[@@unboxed]] record *)
type ('a : k) u = { a : 'a } [@@unboxed]

type ('a : k) pu = #{ a : 'a u }

type ('a : k) ok = 'a pu req_ka
[%%expect{|
type ('a : k) u = { a : 'a; } [@@unboxed]
type ('a : k) pu = #{ a : 'a u; }
type ('a : k) ok = 'a pu req_ka
|}]

type ('a : k) bad = 'a pu req_k
[%%expect{|
Line 1, characters 20-25:
1 | type ('a : k) bad = 'a pu req_k
                        ^^^^^
Error: This type "'a pu" should be an instance of type "('b : k)"
       The kind of 'a pu is k addressable
         because of the definition of pu at line 3, characters 0-32.
       But the kind of 'a pu must be a subkind of k
         because of the definition of req_k at line 5, characters 0-19.
|}]

(* A record or tuple with several components of abstract kind is addressable *)
type r2 = #{ a : tk; b : tk }

type ok = r2 req

type ok = #(tk * tk) req
[%%expect{|
type r2 = #{ a : tk; b : tk; }
type ok = r2 req
type ok = #(tk * tk) req
|}]

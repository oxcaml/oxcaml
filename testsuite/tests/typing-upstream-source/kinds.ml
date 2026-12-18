(* TEST
 readonly_files = "lib.mli lib.ml";
 setup-ocamlc.byte-build-env;
 flags = "-extension layout_poly_alpha";
 module = "lib.mli";
 ocamlc.byte;
 module = "lib.ml";
 ocamlc.byte;
 flags = "-extension-universe no_extensions -I ocamlc.byte ocamlc.byte/lib.cmo";
 expect;
*)

(* A re-export of a type whose parameters have kind [any]. *)

type 'a t = 'a option = None | Some of 'a
[%%expect{|
type 'a t = 'a option = None | Some of 'a
|}]

type 'a l = 'a list = [] | (::) of 'a * 'a l
[%%expect{|
type 'a l = 'a list = [] | (::) of 'a * 'a l
|}]

type ('a, 'b) r = ('a, 'b) result = Ok of 'a | Error of 'b
[%%expect{|
type ('a, 'b) r = ('a, 'b) result = Ok of 'a | Error of 'b
|}]

type 'a rf = 'a ref = { mutable contents : 'a }
[%%expect{|
type 'a rf = 'a ref = { mutable contents : 'a; }
|}]

type ('a, 'b) e = ('a, 'b) Either.t = Left of 'a | Right of 'b
[%%expect{|
type ('a, 'b) e = ('a, 'b) Either.t = Left of 'a | Right of 'b
|}]

type 'a node = 'a Seq.node = Nil | Cons of 'a * 'a Seq.t
[%%expect{|
type 'a node = 'a Seq.node = Nil | Cons of 'a * 'a Seq.t
|}]

module F (X : sig type 'a t = 'a option = None | Some of 'a end) = struct end
module M = F (Option)
[%%expect{|
module F :
  functor (X : sig type 'a t = 'a option = None | Some of 'a end) -> sig end
module M : sig end
|}]

(* In a [with] constraint, a parameter has the kind that the signature gives
   it. *)

module W : sig end = struct
  module type S = sig
    include module type of List with type 'a t := 'a list
  end
end
[%%expect{|
module W : sig end
|}]

module type Alias = Lib.Alias with type 'a t = 'a list
[%%expect{|
module type Alias =
  sig type ('a : any) t = 'a list val f : float# t -> int end
|}]

(* A definition equal to an existing type may give its parameters sub-kinds
   of those that the signature requires. *)

module Sub_kind : Lib.Alias = struct
  type 'a t = 'a list
  let f _ = 0
end
[%%expect{|
module Sub_kind : Lib.Alias
|}]

(* An abstract type may not, nor may a kind that is not a sub-kind. *)

module Abstract : Lib.Abstract = struct
  type 'a t = 'a array
end
[%%expect{|
Lines 1-3, characters 33-3:
1 | .................................struct
2 |   type 'a t = 'a array
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a array end
       is not included in
         Lib.Abstract
       Type declarations do not match:
         type 'a t = 'a array
       is not included in
         type ('a : any) t
       The problem is in the kinds of a parameter:
       The layout of 'a is any.
       But the layout of 'a must be a value layout
         because of the definition of t at line 2, characters 2-22.
       File "lib.mli", line 109, characters 2-19: Expected declaration
|}]

module Phantom : Lib.Phantom = struct
  type 'a t = int
end
[%%expect{|
Lines 1-3, characters 31-3:
1 | ...............................struct
2 |   type 'a t = int
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = int end
       is not included in
         Lib.Phantom
       Type declarations do not match:
         type 'a t = int
       is not included in
         type ('a : float64) t = int
       The problem is in the kinds of a parameter:
       The layout of 'a is float64.
       But the layout of 'a must be a value layout
         because of the definition of t at line 2, characters 2-17.
       File "lib.mli", line 113, characters 2-29: Expected declaration
|}]

(* [$] is an operator. *)

let ( $ ) f x = f x
let two = succ $ 1
[%%expect{|
val ( $ ) : ('a -> 'b) -> 'a -> 'b = <fun>
val two : int = 2
|}]

(* TEST
 flags = "-upstream-source";
 expect;
*)

(* A definition equal to an existing type may restrict the kinds of its
   parameters. *)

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

module S : sig end = struct
  module type S = sig
    include module type of List with type 'a t := 'a list
  end
end
[%%expect{|
module S : sig end
|}]

module F (X : sig type 'a t = 'a option = None | Some of 'a end) = struct end
module M = F (Option)
[%%expect{|
module F :
  functor (X : sig type 'a t = 'a option = None | Some of 'a end) -> sig end
module M : sig end
|}]

(* [$] is an operator. *)

let ( $ ) f x = f x
let two = succ $ 1
[%%expect{|
val ( $ ) : ('a -> 'b) -> 'a -> 'b = <fun>
val two : int = 2
|}]

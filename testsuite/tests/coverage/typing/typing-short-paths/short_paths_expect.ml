(* TEST
 flags = " -short-paths ";
 flags += " -w -63";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-short-paths/short_paths_expect.ml, an expect test. *)

(* The cases of the toplevel tests [short-paths.ml], [pr6836.ml] and
   [pr7543.ml], as an expect test: [-short-paths] prints each type with the
   shortest path that denotes it. *)

module Core = struct
  module Int = struct
    module T = struct
      type t = int
      let (+) x y = x + y
    end
    include T
    module Map = struct type 'a t = Map of 'a let empty = Map 0 end
  end

  module Std = struct
    module Int = Int
  end
end
[%%expect.type {|
module Core :
  sig
    module Int :
      sig
        module T : sig type t = int val ( + ) : t -> t -> t end
        type t = int
        val ( + ) : t -> t -> t
        module Map : sig type 'a t = Map of 'a val empty : int t end
      end
    module Std : sig module Int = Int end
  end
|}]
open Core.Std
[%%expect.type {|

|}]


let x = Int.Map.empty
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Int.Map
|}]
let y = x + x
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: Unbound value x
|}]


(* Avoid ambiguity *)
module M = struct type t = A type u = C end
[%%expect.type {|
module M : sig type t = A type u = C end
|}]
module N = struct type t = B end
[%%expect.type {|
module N : sig type t = B end
|}]
open M
[%%expect.type {|

|}] 
open N
[%%expect.type {|

|}]
let x = A
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: Unbound constructor A
|}]
let x = B
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: Unbound constructor B
|}]
let x = C
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: Unbound constructor C
|}]


include M
[%%expect.type {|
type t = M.t = A
type u = M.u = C
|}] 
open M
[%%expect.type {|

|}]
let x = C
[%%expect.type {|
val x : u
|}]


module L = struct type v = V end
[%%expect.type {|
module L : sig type v = V end
|}]
open L
[%%expect.type {|

|}]
let x = V
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: Unbound constructor V
|}]
module L = struct type v = V end
[%%expect.type {|
module L : sig type v = V end
|}]
open L
[%%expect.type {|

|}]
let x = V
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: Unbound constructor V
|}]


type t1 = A
[%%expect.type {|
type t1 = A
|}]
module M1 = struct type u = v and v = t1 end
[%%expect.type {|
module M1 : sig type u = v and v = t1 end
|}]
module N1 = struct type u = v and v = M1.v end
[%%expect.type {|
module N1 : sig type u = v and v = t1 end
|}]
type t1 = B
[%%expect.type {|
type t1 = B
|}]
module N2 = struct type u = v and v = M1.v end
[%%expect.type {|
module N2 : sig type u = v and v = t1/2 end
|}]


(* PR#6566 *)
module type PR6566 = sig type t = string end
[%%expect.type {|
module type PR6566 = sig type t = string end
|}]
module PR6566 = struct type t = int end
[%%expect.type {|
module PR6566 : sig type t = int end
|}]
module PR6566' : PR6566 = PR6566
[%%expect.error {|
File "_", line 1, characters 26-32:
Error: Signature mismatch:
       Modules do not match: sig type t = int end is not included in PR6566
       Type declarations do not match:
         type t = int
       is not included in
         type t = string
       The type t is not equal to the type string
       File "<phrase_25>", line 1, characters 25-40: Expected declaration
       File "<phrase_26>", line 1, characters 23-35: Actual declaration
|}]


module A = struct module B = struct type t = T end end
[%%expect.type {|
module A : sig module B : sig type t = T end end
|}]
module M2 = struct type u = A.B.t type foo = int type v = A.B.t end
[%%expect.type {|
module M2 : sig type u = A.B.t type foo = int type v = u end
|}]


(* PR#6836: printing types whose expansion drops or reorders parameters. *)
type t = [`A | `B]
[%%expect.type {|
type t = [ `A | `B ]
|}]
type 'a u = t
[%%expect.type {|
type 'a u = t
|}]
let a : [< int u] = `A
[%%expect.type {|
val a : [< t > `A ]
|}]
type 'a s = 'a
[%%expect.type {|
type 'a s = 'a
|}]
let b : [< t s] = `B
[%%expect.type {|
val b : [< t > `B ]
|}]


(* PR#7543: packed modules don't respect the arity of type constructors. *)
module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module N = struct type 'a t = 'a end
[%%expect.type {|
module N : sig type 'a t = 'a end
|}]
let f (module M:S with type t = unit) = ()
[%%expect.type {|
val f : (module S with type t = unit) -> unit
|}]
let () = f (module N)
[%%expect.error {|
File "_", line 1, characters 19-20:
Error: Signature mismatch:
       Modules do not match: sig type 'a t = 'a end is not included in S
       Type declarations do not match:
         type 'a t = 'a
       is not included in
         type t
       They have different arities.
       File "<phrase_35>", line 1, characters 20-26: Expected declaration
       File "<phrase_36>", line 1, characters 18-32: Actual declaration
|}]


(* Abbreviations that reorder or drop their parameters. *)
type ('a, 'b) pr = P of 'a * 'b
[%%expect.type {|
type ('a, 'b) pr = P of 'a * 'b
|}]
type ('a, 'b) swap = ('b, 'a) pr
[%%expect.type {|
type ('a, 'b) swap = ('b, 'a) pr
|}]
type ('a, 'b) swap2 = ('b, 'a) swap
[%%expect.type {|
type ('a, 'b) swap2 = ('b, 'a) swap
|}]
type ('a, 'b) first = 'a
[%%expect.type {|
type ('a, 'b) first = 'a
|}]
let f (x : (int, string) swap2) (y : (bool, int) first) = (x, y)
[%%expect.type {|
val f : (int, string) swap2 -> (bool -> (int, string) swap2 * bool) @ local
|}]
let _ = (f : int)
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The value f has type
         (int, string) swap2 -> bool -> (int, string) swap2 * bool
       but an expression was expected of type int
|}]


(* Types shadowed by opens, and their unboxed versions. *)
module A = struct type t = { x : int } end
[%%expect.type {|
module A : sig type t = { x : int; } end
|}]
open A
[%%expect.type {|

|}]
module B = struct type t = { y : int } end
[%%expect.type {|
module B : sig type t = { y : int; } end
|}]
open B
[%%expect.type {|

|}]
let f (x : A.t) (y : B.t) = (x, y)
[%%expect.type {|
val f : A.t -> B.t -> A.t * B.t
|}]
let _ = (f : int)
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The value f has type A.t -> B.t -> A.t * B.t
       but an expression was expected of type int
|}]


(* CR-someday: these should be printed as [A.t#] and [B.t#], as [f]'s
   are as [A.t] and [B.t]: [t/1#] isn't a type that can be written. *)
let g (x : A.t#) (y : B.t#) = (x, y)
[%%expect.type {|
val g : A.t# -> B.t# -> A.t# * B.t#
|}]
let _ = (g : int)
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The value g has type A.t# -> B.t# -> A.t# * B.t#
       but an expression was expected of type int
|}]


type u = { z : int }
[%%expect.type {|
type u = { z : int; }
|}]
type u = { w : int }
[%%expect.type {|
type u = { w : int; }
|}]
let h (x : u#) = x
[%%expect.type {|
val h : u# -> u#
|}]
let _ = (h : int)
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The value h has type u# -> u# but an expression was expected of type
         int
|}]


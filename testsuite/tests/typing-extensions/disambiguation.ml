(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
(** Test type-directed disambiguation and spellchecker hints *)

type t = ..
type t += Alpha | Aleph

module M = struct
  type w = ..
  type w += Alpha | Beta ;;
  type t += Beth
end;;

module F(X:sig end) = struct type u = .. type t += Gamma type u += Gamme end;;
module X = struct end;;
[%%expect.type {|
type t = ..
type t += Alpha | Aleph
module M : sig type w = .. type w += Alpha | Beta type t += Beth end
module F :
  functor (X : sig end) ->
    sig type u = .. type t += Gamma type u += Gamme end
module X : sig end
|}]

let x: t = Alph;;
[%%expect.error {|
Line 1, characters 11-15:
1 | let x: t = Alph;;
               ^^^^
Error: This variant expression is expected to have type "t"
       There is no constructor "Alph" within type "t"
Hint:             Did you mean "Aleph" or "Alpha"?
|}]
[%%expect.type {|
|}]

open M;;
let y : w = Alha;;
[%%expect.error {|
Line 2, characters 8-9:
2 | let y : w = Alha;;
            ^
Error: Unbound type constructor "w"
|}]
[%%expect.type {|
|}]

let z: t = Bet;;
[%%expect.error {|
Line 1, characters 11-14:
1 | let z: t = Bet;;
               ^^^
Error: This variant expression is expected to have type "t"
       There is no constructor "Bet" within type "t"
|}]
[%%expect.type {|
|}]


module N = F(X);;
open N
let g = (Gamm:t);;
[%%expect.error {|
Line 3, characters 9-13:
3 | let g = (Gamm:t);;
             ^^^^
Error: This variant expression is expected to have type "t"
       There is no constructor "Gamm" within type "t"
|}]
[%%expect.type {|
module N : sig type u = F(X).u = .. type t += Gamma type u += Gamme end
|}];;

raise Not_Found;;
[%%expect.error {|
Line 1, characters 6-15:
1 | raise Not_Found;;
          ^^^^^^^^^
Error: This variant expression is expected to have type "exn"
       There is no constructor "Not_Found" within type "exn"
Hint:             Did you mean "Not_found"?
|}]
[%%expect.type {|
|}]

(** Aliasing *)
type r = ..;;
module M = struct
  type t = r = ..
  type s = t = ..
  module N = struct
    type u = s = ..
    type u += Foo
  end
end
open M.N;;

type exn += Foo;;

let x : r = Foo;;
[%%expect.error {|
Line 14, characters 12-15:
14 | let x : r = Foo;;
                 ^^^
Error: This variant expression is expected to have type "r"
       There is no constructor "Foo" within type "r"
|}]
[%%expect.type {|
type r = ..
module M :
  sig
    type t = r = ..
    type s = t = ..
    module N : sig type u = s = .. type u += Foo end
  end
type exn += Foo
|}]

(** Closed open extensible type support *)

module M : sig
  type t = private ..
  type t += Aleph
end = struct
  type t = ..
  type t += Aleph
end;;
open M;;

type exn += Aleph ;;
[%%expect.type {|
module M : sig type t = private .. type t += Aleph end
type exn += Aleph
|}]

let x : t = Aleph;;
[%%expect.type {|
val x : t
|}]

module F(X: sig type t = .. end ) = struct type X.t+= Beth end
module X = struct type t = .. end
module FX = F(X) open FX
type exn += Beth;;
let x : X.t = Beth;;
[%%expect.error {|
Line 5, characters 14-18:
5 | let x : X.t = Beth;;
                  ^^^^
Error: This variant expression is expected to have type "X.t"
       There is no constructor "Beth" within type "X.t"
|}]
[%%expect.type {|
module F : functor (X : sig type t = .. end) -> sig type X.t += Beth end
module X : sig type t = .. end
module FX : sig type X.t += Beth end
type exn += Beth
|}]

(** Aliasing *)

type x = ..
type x += Alpha
module P = struct type p = x end

let x: P.p = Alha;;
[%%expect.error {|
Line 7, characters 13-17:
7 | let x: P.p = Alha;;
                 ^^^^
Error: This variant expression is expected to have type "P.p"
       There is no constructor "Alha" within type "x"
Hint:             Did you mean "Alpha"?
|}]
[%%expect.type {|
type x = ..
type x += Alpha
module P : sig type p = x end
|}]

module M = struct type t = .. type t += T end
module N = struct type s = M.t end
let y: N.s = T ;;
[%%expect.error {|
Line 3, characters 13-14:
3 | let y: N.s = T ;;
                 ^
Error: This variant expression is expected to have type "N.s"
       There is no constructor "T" within type "M.t"
|}]
[%%expect.type {|
module M : sig type t = .. type t += T end
module N : sig type s = M.t end
|}]

(** Pattern matching *)
type x' = ..
type x' += A | B
type u = A | B
module M = struct type y = .. type y+= A|B end
open M
let f: x' -> int = function A -> 1 | B -> 2 | _ -> 0;;
[%%expect.error {|
|}]
[%%expect.type {|
type x' = ..
type x' += A | B
type u = A | B
module M : sig type y = .. type y += A | B  end
val f : x' -> int
|}]

(** Local exception *)
let x =
  let exception Local in
  raise Locl;;
[%%expect.error {|
Line 3, characters 8-12:
3 |   raise Locl;;
            ^^^^
Error: This variant expression is expected to have type "exn"
       There is no constructor "Locl" within type "exn"
Hint:             Did you mean "Local"?
|}]
[%%expect.type {|
|}]

let x =
  let exception Local in
  let module M = struct type t = .. type t+= Local end in
  let open M in
  (Local:exn);;
[%%expect.type {|
val x : exn
|}]

(** Path capture *)
module M = struct type t = .. type t += T end
open M
let f = (=) M.T
module M' = struct type t = .. type t += S end
open M'
let y = f T ;;
[%%expect.error {|
Line 6, characters 10-11:
6 | let y = f T ;;
              ^
Error: This variant expression is expected to have type "M.t"
       There is no constructor "T" within type "M.t"
|}]
[%%expect.type {|
module M : sig type t = .. type t += T end
val f : M.t -> bool
module M' : sig type t = .. type t += S end
|}]

(** Amniguity warning *)
[@@@warning "+41"];;
type a = Unique
type t = ..
type t += Unique
module M'' = struct type s = .. type s+= Unique end open M''
type b = Unique
let x = Unique;;
[%%expect.type {|
type a = Unique
type t = ..
type t += Unique
module M'' : sig type s = .. type s += Unique end
type b = Unique
val x : b
|}]

(* Optional argument defaults *)
module M_3 = struct
  type t = A | B
end;;

let f1 ?(x : M_3.t = A) () = ();;
let f2 ?x:(_ : M_3.t = A) () = ();;
let f3 ?x:((_ : M_3.t) = A) () = ();;

[%%expect.type {|
module M_3 : sig type t = A | B end
val f1 : ?x:M_3.t -> unit -> unit
val f2 : ?x:M_3.t -> unit -> unit
val f3 : ?x:M_3.t -> unit -> unit
|}]

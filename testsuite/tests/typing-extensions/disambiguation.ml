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
|}]

let x : t = Aleph;;
[%%expect.type {|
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
|}]

(** Pattern matching *)
type x = ..
type x += A | B
type u = A | B
module M = struct type y = .. type y+= A|B end
open M
let f: x -> int = function A -> 1 | B -> 2 | _ -> 0;;
[%%expect.error {|
Line 1, characters 0-11:
1 | type x = ..
    ^^^^^^^^^^^
Error: Illegal shadowing of included type "x/2" by "x/1".
Line 3, characters 0-11:
3 | type x = ..
    ^^^^^^^^^^^
  Type "x/2" came from this include.
Line 4, characters 10-15:
4 | type x += Alpha
              ^^^^^
  The extension constructor "Alpha" has no valid type if "x/2" is shadowed.
|}]
[%%expect.type {|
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
|}]

(** Path capture *)
module M = struct type t = .. type t += T end
open M
let f = (=) M.T
module M = struct type t = .. type t += S end
open M
let y = f T ;;
[%%expect.error {|
Line 6, characters 10-11:
6 | let y = f T ;;
              ^
Error: This variant expression is expected to have type "M/2.t"
       There is no constructor "T" within type "M/2.t"
|}]
[%%expect.type {|
|}]

(** Amniguity warning *)
[@@@warning "+41"];;
type a = Unique
type t = ..
type t += Unique
module M = struct type s = .. type s+= Unique end open M
type b = Unique
let x = Unique;;
[%%expect.type {|
|}]

(* Optional argument defaults *)
module M = struct
  type t = A | B
end;;

let f1 ?(x : M.t = A) () = ();;
let f2 ?x:(_ : M.t = A) () = ();;
let f3 ?x:((_ : M.t) = A) () = ();;

[%%expect.type {|
|}]

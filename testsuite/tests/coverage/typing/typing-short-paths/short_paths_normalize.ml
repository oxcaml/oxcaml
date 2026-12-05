(* TEST
 flags = " -short-paths ";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-short-paths/short_paths_normalize.ml, an expect test. *)

(* With -short-paths, a type abbreviation that drops or reorders its
   parameters is printed as the type it expands to, applied to the right
   arguments. *)
type 'd u = U of 'd
[%%expect.type {|
type 'd u = U of 'd
|}]
type ('c, 'd) w = 'd u
[%%expect.type {|
type ('c, 'd) w = 'd u
|}]
type ('a, 'b, 'e) t = ('e, 'b) w
[%%expect.type {|
type ('a, 'b, 'e) t = 'b u
|}]
let f (x : (int, string, bool) t) = (x : int)
[%%expect.error {|
File "_", line 1, characters 37-38:
Error: The value x has type string u but an expression was expected of type
         int
|}]


type ('a, 'b) v = 'b
[%%expect.type {|
type ('a, 'b) v = 'b
|}]
type ('a, 'b, 'c) s = ('c, 'a) v
[%%expect.type {|
type ('a, 'b, 'c) s = 'a
|}]
let f (x : (int, string, bool) s list) = (x : string)
[%%expect.error {|
File "_", line 1, characters 42-43:
Error: The value x has type int list but an expression was expected of type
         string
|}]


(* A type abbreviation of a type of a functor application. *)
module F (X : sig end) = struct type t = A end
[%%expect.type {|
module F : functor (X : sig end) -> sig type t = A end
|}]
module X = struct end
[%%expect.type {|
module X : sig end
|}]
type t = F(X).t
[%%expect.type {|
type t = F(X).t
|}]
type a = int
[%%expect.type {|
type a = int
|}]
let f (x : F(X).t) = (x : int)
[%%expect.error {|
File "_", line 1, characters 22-23:
Error: The value x has type t but an expression was expected of type a
|}]


(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/name_existentials.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type _ ty = Int : int ty
[%%expect.type {|
type _ ty = Int : int ty
|}]
type dyn = Dyn : 'a ty * 'a -> dyn
[%%expect.type {|
type dyn = Dyn : 'a ty * 'a -> dyn
|}]

let ko1 = function Dyn (type a) (w, x) -> ()
[%%expect.error {|
File "_", line 1, characters 32-38:
Error: Existential types introduced in a constructor pattern
       must be bound by a type constraint on the argument.
|}]

let ko1 = function Dyn (type a) (w, x : _) -> ()
[%%expect.error {|
File "_", line 1, characters 40-41:
Error: This type does not bind all existentials in the constructor:
         type a. 'a ty * 'a
|}]

let ko2 = function Dyn (type a b) (a, x : a ty * b) -> ignore (x : b)
[%%expect.error {|
File "_", line 1, characters 42-50:
Error: The local name b can only be given to an existential variable
       introduced by this GADT constructor.
       The type annotation tries to bind it to the name a
       that is already bound.
|}]

(* with GADT unification *)
type _ expr =
  | Int : int -> int expr
  | Add : (int -> int -> int) expr
  | App : ('a -> 'b) expr * 'a expr -> 'b expr
[%%expect.type {|
type _ expr =
    Int : int -> int expr
  | Add : (int -> int -> int) expr
  | App : ('a -> 'b) expr * 'a expr -> 'b expr
|}]

let rec eval : type t. t expr -> t = function
    Int n -> n
  | Add -> (+)
  | App (type a) (f, x : _ * a expr) -> eval f (eval x : a)
[%%expect.type {|
val eval : 't expr -> 't
|}]

let rec test : type a. a expr -> a = function
  | Int (type b) (n : a) -> n
  | Add -> (+)
  | App (type b) (f, x : (b -> a) expr * _) -> test f (test x : b)
[%%expect.error {|
File "_", line 1, characters 22-23:
Error: The local name b can only be given to an existential variable
       introduced by this GADT constructor.
       The type annotation tries to bind it to the type 'a
       that is not a locally abstract type.
|}]

let () =
  match None with
  | None _ -> ()
  | Some _ -> ()
[%%expect.warn {|
File "_", line 2, characters 9-10:
Warning 28 [wildcard-arg-to-constant-constr]: wildcard pattern given as argument to a constant constructor
|}]
[%%expect.type {|

|}]

(* Also allow annotations on multiary constructors *)
type ('a,'b) pair = Pair of 'a * 'b
[%%expect.type {|
type ('a, 'b) pair = Pair of 'a * 'b
|}]

let f = function Pair (x, y : int * _) -> x + y
[%%expect.type {|
val f : (int, int) pair -> int
|}]

(* #11891: allow naming more types *)
(* We stillonly allow to name freshly introduced existentials *)
type _ ty =
  | Int : int ty
  | Pair : 'b ty * 'c ty -> ('b * 'c) ty
[%%expect.type {|
type _ ty = Int : int ty | Pair : 'b ty * 'c ty -> ('b * 'c) ty
|}]
let rec example : type a . a ty -> a = function
| Int -> 0
| Pair (x, y) -> (example x, example y)
[%%expect.type {|
val example : 'a ty -> 'a
|}]
let rec example : type a . a ty -> a = function
| Int -> 0
| Pair (type b c) (x, y : b ty * c ty) -> (example x, example y)
[%%expect.type {|
val example : 'a ty -> 'a
|}]

let rec example : type a . a ty -> a = function
| Int -> 0
| Pair (type b c) (x, y : b ty * c ty) -> (example x, example (*error*)x)
[%%expect.error {|
File "_", line 2, characters 71-72:
Error: The value x has type b ty but an expression was expected of type $1 ty
       Type b = $0 is not compatible with type $1
|}]

type _ th =
  | Thunk : 'a * ('a -> 'b) -> 'b th
[%%expect.type {|
type _ th = Thunk : 'a * ('a -> 'b) -> 'b th
|}]
let f1 (type a) : a th -> a = function
  | Thunk (type b) (x, f : b * (b -> _)) -> f x
[%%expect.type {|
val f1 : 'a th -> 'a
|}]
let f2 (type a) : a th -> a = function
  | Thunk (type b c) (x, f : b * (b -> c)) -> f x
[%%expect.error {|
File "_", line 1, characters 29-41:
Error: The local name c can only be given to an existential variable
       introduced by this GADT constructor.
       The type annotation tries to bind it to the name a
       that was defined before.
|}]

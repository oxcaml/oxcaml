(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/test.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module PR6220 = struct
  type 'a t = I : int t | F : float t
  let f : int t -> int = function I -> 1
  let g : int t -> int = function I -> 1 | _ -> 2 (* warn *)
end
[%%expect.warn {|
File "_", line 3, characters 43-44:
Warning 56 [unreachable-case]: this match case is unreachable.
  Consider replacing it with a refutation case <pat> -> .
|}]
[%%expect.type {|
module PR6220 :
  sig
    type 'a t = I : int t | F : float t
    val f : int t -> int
    val g : int t -> int
  end
|}]
;;

module PR6801 = struct
  type _ value =
    | String : string -> string value
    | Float : float -> float value
    | Any

  let print_string_value (x : string value) =
    match x with
    | String s -> print_endline s (* warn : Any *)
end
[%%expect.warn {|
File "_", lines 7-8, characters 4-33:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Any
|}]
[%%expect.type {|
module PR6801 :
  sig
    type _ value =
        String : string -> string value
      | Float : float -> float value
      | Any
    val print_string_value : string value -> unit
  end
|}]
;;

module Rectype =
  struct
    type (_,_) t = C : ('a,'a) t
    let f : type s. (s, s*s) t -> unit =
      fun C -> () (* here s = s*s! *)
  end
[%%expect.type {|
module Rectype :
  sig type (_, _) t = C : ('a, 'a) t val f : ('s, 's * 's) t -> unit end
|}]
;;
;;

type (_,_) eq = Eq : ('a,'a) eq
[%%expect.type {|
type (_, _) eq = Eq : ('a, 'a) eq
|}]

let f : type a b. (a,b) eq -> (<m : a; ..> as 'c) -> (<m : b; ..> as 'c) =
  fun Eq o -> o
[%%expect.error {|
File "_", line 1, characters 18-72:
Error: The universal type variable 'b cannot be generalized:
       it is already bound to another variable.
|}]
;; (* fail *)
;;

let f : type a b. (a,b) eq -> [> `A of a | `B] -> [`A of b | `B] =
  fun eq o ->
    ignore (o : [< `A of a | `B]);
    let r : [`A of b | `B] = match eq with Eq -> o in (* fail with principal *)
    r
[%%expect.error {|
File "_", lines 1-4, characters 4-5:
Error: This expression has type
         ('a, 'b) eq -> [ `A of 'a | `B ] -> [ `A of 'b | `B ]
       but an expression was expected of type
         ('a, 'b) eq -> [> `A of 'a | `B ] -> [ `A of 'b | `B ]
       The second variant type is bound to the universal type variable 'c,
       it cannot be closed
|}]
;;

(* Pattern matching *)
type 'a t =
    A of int | B of bool | C of float | D of 'a
[%%expect.type {|
type 'a t = A of int | B of bool | C of float | D of 'a
|}]

type _ ty =
  | TE : 'a ty -> 'a array ty
  | TA : int ty
  | TB : bool ty
  | TC : float ty
  | TD : string -> bool ty
[%%expect.type {|
type _ ty =
    TE : 'a ty -> 'a array ty
  | TA : int ty
  | TB : bool ty
  | TC : float ty
  | TD : string -> bool ty
|}]

let f : type a. a ty -> a t -> int = fun x y ->
  match x, y with
  | _, A z -> z
  | _, B z -> if z then 1 else 2
  | _, C z -> truncate z
  | TE TC, D [|1.0|] -> 14
  | TA, D 0 -> -1
  | TA, D z -> z
  | TD "bye", D false -> 13
  | TD "hello", D true -> 12
 (* | TB, D z -> if z then 1 else 2 *)
  | TC, D z -> truncate z
  | _, D _ -> 0
[%%expect.type {|
val f : 'a ty -> 'a t -> int
|}]
;;
;;

let f : type a. a ty -> a t -> int = fun x y ->
  match y, x with
  | A z, _ -> z
  | B z, _ -> if z then 1 else 2
  | C z, _ -> truncate z
  | D [|1.0|], TE TC -> 14
  | D 0, TA -> -1
  | D z, TA -> z
[%%expect.error {|
File "_", line 5, characters 6-13:
Error: This pattern matches values of type 'a array
       but a pattern was expected which matches values of type a
|}]
;; (* fail *)
;;

(* PR#5425 and PR#5427 *)
type _ int_foo =
  | IF_constr : <foo:int; ..> int_foo
[%%expect.type {|
type _ int_foo = IF_constr : < foo : int; .. > int_foo
|}]

type _ int_bar =
  | IB_constr : <bar:int; ..> int_bar
[%%expect.type {|
type _ int_bar = IB_constr : < bar : int; .. > int_bar
|}]
;;

let g (type t) (x:t) (e : t int_foo) (e' : t int_bar) =
  let IF_constr, IB_constr = e, e' in
  (x:<foo:int>)
[%%expect.error {|
File "_", line 2, characters 3-4:
Error: The value x has type t = < foo : int; .. >
       but an expression was expected of type < foo : int >
       Type $0 = < bar : int; .. > is not compatible with type <  >
       The second object type has no method bar
|}]
;;
;;

let g (type t) (x:t) (e : t int_foo) (e' : t int_bar) =
  let IF_constr, IB_constr = e, e' in
  (x:<foo:int;bar:int>)
[%%expect.error {|
File "_", line 2, characters 3-4:
Error: The value x has type t = < foo : int; .. >
       but an expression was expected of type < bar : int; foo : int >
       Type $0 = < bar : int; .. > is not compatible with type < bar : int >
       The first object type has an abstract row, it cannot be closed
|}]
;;
;;

let f : type a b. (a,b) eq -> (a,int) eq -> a -> b -> _ = fun ab aint a b ->
  let Eq = aint in
  let x =
    let Eq = ab in
    if true then a else b
  in ignore x
[%%expect.warn {|
File "_", line 2, characters 6-7:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.error {|
File "_", line 4, characters 24-25:
Error: The value b has type b = int but an expression was expected of type
         a = int
       This instance of int is ambiguous:
       it would escape the scope of its equation
|}]
;; (* ok *)
;;

module M = struct
  type t
end
[%%expect.type {|
module M : sig type t end
|}]
type (_,_) eq = Refl: ('a,'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]
let f (x:M.t) (y: (M.t, int -> int) eq) =
  let Refl = y in
  if true then x else fun x -> x + 1
[%%expect.error {|
File "_", line 2, characters 22-36:
Error: This expression has type 'a -> 'b
       but an expression was expected of type M.t = int -> int
       This instance of int -> int is ambiguous:
       it would escape the scope of its equation
|}]

(* Check got/expected when the order changes *)
module M = struct
  type t
end
[%%expect.type {|
module M : sig type t end
|}]
type (_,_) eq = Refl: ('a,'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]
let f w (x:M.t) (y: (M.t, <m:int>) eq) =
  let Refl = y in
  let z = if true then w else x in
  z#m
[%%expect.error {|
File "_", line 3, characters 2-3:
Error: This expression has type M.t but an expression was expected of type
         < m : 'a; .. >
       This instance of < m : int > is ambiguous:
       it would escape the scope of its equation
|}]

type (_,_) eq = Refl: ('a,'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]
module M = struct
  type t = C : (<m:int; ..> as 'a) * ('a, <m:int; b:bool>) eq -> t
end
[%%expect.type {|
module M :
  sig
    type t =
        C : (< m : int; .. > as 'a) * ('a, < b : bool; m : int >) eq -> t
  end
|}]
let f (C (x,y) : M.t) =
  let g w =
    let Refl = y in
    let z = if true then w else x in
    z#b
  in ()
[%%expect.warn {|
File "_", line 1, characters 6-7:
Warning 26 [unused-var]: unused variable g.
|}]
[%%expect.error {|
File "_", line 4, characters 4-5:
Error: This expression has type $a = < b : bool >
       but an expression was expected of type < b : 'a; .. >
       This instance of < b : bool > is ambiguous:
       it would escape the scope of its equation
       Hint: $a is an existential type bound by the constructor C.
|}]

(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(*
   Implicit unpack allows the signature in (val ...) expressions to be omitted.

   It also adds (module M : S) and (module M) patterns, relying on
   implicit (val ...) for the implementation. Such patterns can only
   be used in function definition, match clauses, and let ... in.

   New: implicit pack is also supported, and you only need to be able
   to infer the the module type path from the context.
 *)
(* ocaml -principal *)

(* Use a module pattern *)
let sort (type s) (module Set : Set.S with type elt = s) l =
  Set.elements (List.fold_right Set.add l Set.empty)
;;
[%%expect.type {|
|}];;

(* No real improvement here? *)
let make_set (type s) cmp : (module Set.S with type elt = s) =
  (module Set.Make (struct type t = s let compare = cmp end))
;;
[%%expect.type {|
|}];;

(* No type annotation here *)
let sort_cmp (type s) cmp =
  sort (module Set.Make (struct type t = s let compare = cmp end))
;;
[%%expect.type {|
|}];;

module type S = sig type t val x : t end;;
[%%expect.type {|
|}];;

let f (module M : S with type t = int) = M.x;;
[%%expect.type {|
|}];;

let f (module M : S with type t = 'a) = M.x;; (* Error *)
[%%expect.error {|
Line 1, characters 14-15:
1 | let f (module M : S with type t = 'a) = M.x;; (* Error *)
                  ^
Error: The type of this packed module contains variables:
       "(module S with type t = 'a)"
|}]
[%%expect.type {|
|}];;

let f (type a) (module M : S with type t = a) = M.x;;
f (module struct type t = int let x = 1 end);;
[%%expect.type {|
|}];;

(***)

type 'a s = {s: (module S with type t = 'a)};;
[%%expect.type {|
|}];;

{s=(module struct type t = int let x = 1 end)};;
[%%expect.type {|
|}];;

let f {s=(module M)} = M.x;; (* Error *)
[%%expect.error {|
Line 1, characters 9-19:
1 | let f {s=(module M)} = M.x;; (* Error *)
             ^^^^^^^^^^
Error: The type of this packed module contains variables:
       "(module S with type t = 'a)"
|}]
[%%expect.type {|
|}];;

let f (type a) ({s=(module M)} : a s) = M.x;;
[%%expect.type {|
|}];;

type s = {s: (module S with type t = int)};;
let f {s=(module M)} = M.x;;
let f {s=(module M)} {s=(module N)} = M.x + N.x;;
[%%expect.type {|
|}];;

(***)

module type S = sig val x : int end;;
[%%expect.type {|
|}];;

let f (module M : S) y (module N : S) = M.x + y + N.x;;
[%%expect.type {|
|}];;

let m = (module struct let x = 3 end);; (* Error *)
[%%expect.error {|
Line 1, characters 8-37:
1 | let m = (module struct let x = 3 end);; (* Error *)
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The signature for this packaged module couldn't be inferred.
|}]
[%%expect.type {|
|}];;

let m = (module struct let x = 3 end : S);;
[%%expect.type {|
|}];;

f m 1 m;;
[%%expect.type {|
|}];;
f m 1 (module struct let x = 2 end);;
[%%expect.type {|
|}];;

(***)

let (module M) = m in M.x;;
[%%expect.type {|
|}];;

let (module M) = m;; (* Error: only allowed in [let .. in] *)
[%%expect.error {|
Line 1, characters 4-14:
1 | let (module M) = m;; (* Error: only allowed in [let .. in] *)
        ^^^^^^^^^^
Error: Modules are not allowed in this pattern.
|}]
[%%expect.type {|
|}];;

class c = let (module M) = m in object end;; (* Error again *)
[%%expect.error {|
Line 1, characters 14-24:
1 | class c = let (module M) = m in object end;; (* Error again *)
                  ^^^^^^^^^^
Error: Modules are not allowed in this pattern.
|}]
[%%expect.type {|
|}];;

module M = (val m);;
[%%expect.type {|
|}];;

(***)

module type S' = sig val f : int -> int end;;
[%%expect.type {|
|}];;

(* Even works with recursion, but must be fully explicit *)
let rec (module M : S') =
  (module struct let f n = if n <= 0 then 1 else n * M.f (n-1) end : S')
in M.f 3;;
[%%expect.type {|
|}];;

(* Subtyping *)

module type S = sig type t type u val x : t * u end

let f (l : (module S with type t = int and type u = bool) list) =
  (l :> (module S with type u = bool) list)
;;
[%%expect.error {|
Line 1, characters 0-51:
1 | module type S = sig type t type u val x : t * u end
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included module type "S/2" by "S/3".
Line 1, characters 0-35:
1 | module type S = sig val x : int end;;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Module type "S/2" came from this include.
Line 1, characters 4-5:
1 | let m = (module struct let x = 3 end : S);;
        ^
  The value "m" has no valid type if "S/2" is shadowed.
|}]
[%%expect.type {|
|}];;

(* GADTs from the manual *)
(* the only modification is in to_string *)

module TypEq : sig
  type ('a, 'b) t
  val apply: ('a, 'b) t -> 'a -> 'b
  val refl: ('a, 'a) t
  val sym: ('a, 'b) t -> ('b, 'a) t
end = struct
  type ('a, 'b) t = ('a -> 'b) * ('b -> 'a)
  let refl = (fun x -> x), (fun x -> x)
  let apply (f, _) x = f x
  let sym (f, g) = (g, f)
end

module rec Typ : sig
  module type PAIR = sig
    type t and t1 and t2
    val eq: (t, t1 * t2) TypEq.t
    val t1: t1 Typ.typ
    val t2: t2 Typ.typ
  end

  type 'a typ =
    | Int of ('a, int) TypEq.t
    | String of ('a, string) TypEq.t
    | Pair of (module PAIR with type t = 'a)
end = Typ

let int = Typ.Int TypEq.refl

let str = Typ.String TypEq.refl

let pair (type s1) (type s2) t1 t2 =
  let module P = struct
    type t = s1 * s2
    type t1 = s1
    type t2 = s2
    let eq = TypEq.refl
    let t1 = t1
    let t2 = t2
  end in
  Typ.Pair (module P)

open Typ
let rec to_string: 'a. 'a Typ.typ -> 'a -> string =
  fun (type s) t x ->
    match (t : s typ) with
    | Int eq -> Int.to_string (TypEq.apply eq x)
    | String eq -> Printf.sprintf "%S" (TypEq.apply eq x)
    | Pair (module P) ->
        let (x1, x2) = TypEq.apply P.eq x in
        Printf.sprintf "(%s,%s)" (to_string P.t1 x1) (to_string P.t2 x2)
;;
[%%expect.error {|
Line 45, characters 17-20:
45 |     match (t : s typ) with
                      ^^^
Error: Unbound type constructor "typ"
|}]
[%%expect.type {|
|}];;

(* Wrapping maps *)
module type MapT = sig
  include Map.S
  type data
  type map
  val of_t : data t -> map
  val to_t : map -> data t
end

type ('k,'d,'m) map =
    (module MapT with type key = 'k and type data = 'd and type map = 'm)

let add (type k) (type d) (type m) (m:(k,d,m) map) x y s =
   let module M =
     (val m:MapT with type key = k and type data = d and type map = m) in
   M.of_t (M.add x y (M.to_t s))

module SSMap = struct
  include Map.Make(String)
  type data = string
  type map = data t
  let of_t x = x
  let to_t x = x
end
;;
[%%expect.type {|
|}];;

let ssmap =
  (module SSMap:
   MapT with type key = string and type data = string and type map = SSMap.map)
;;
[%%expect.type {|
|}];;

let ssmap =
  (module struct include SSMap end :
   MapT with type key = string and type data = string and type map = SSMap.map)
;;
[%%expect.type {|
|}];;

let ssmap =
  (let module S = struct include SSMap end in (module S) :
  (module
   MapT with type key = string and type data = string and type map = SSMap.map))
;;
[%%expect.type {|
|}];;

let ssmap =
  (module SSMap: MapT with type key = _ and type data = _ and type map = _)
;;
[%%expect.type {|
|}];;

let ssmap : (_,_,_) map = (module SSMap);;
[%%expect.type {|
|}];;

add ssmap;;
[%%expect.type {|
|}];;

(*****)

module type S = sig type t end

let x =
  (module struct type elt = A type t = elt list end : S with type t = _ list)
;;
[%%expect.error {|
Line 4, characters 10-51:
4 |   (module struct type elt = A type t = elt list end : S with type t = _ list)
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The type "t" in this module cannot be exported.
       Its type contains local dependencies: "elt list"
|}]
[%%expect.type {|
|}];;

type 'a s = (module S with type t = 'a);;
[%%expect.type {|
|}];;

let x : 'a s = (module struct type t = int end);;
[%%expect.type {|
|}];;

let x : 'a s = (module struct type t = A end);;
[%%expect.error {|
Line 1, characters 23-44:
1 | let x : 'a s = (module struct type t = A end);;
                           ^^^^^^^^^^^^^^^^^^^^^
Error: The type "t" in this module cannot be exported.
       Its type contains local dependencies: "t"
|}]
[%%expect.type {|
|}];;

let x : 'a s = (module struct end);;
[%%expect.error {|
Line 1, characters 23-33:
1 | let x : 'a s = (module struct end);;
                           ^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match: sig end is not included in S
       The type "t" is required but not provided
|}]
[%%expect.type {|
|}];;

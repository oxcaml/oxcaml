(* TEST
 oxpect;
*)

(* [%%expect.type] shows the signature of the item before it. *)

let x = 42.0
[%%expect.type {|
val x : float
|}]

type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree

let rec size = function
  | Leaf -> 0
  | Node (l, _, r) -> size l + 1 + size r
[%%expect.type {|
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
val size : 'a tree -> int
|}]

module M = struct
  let id x = x
  type t = int
end
[%%expect.type {|
module M : sig val id : 'a -> 'a type t = int end
|}]

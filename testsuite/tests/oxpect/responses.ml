(* TEST
 oxpect;
*)

(* Items' responses are as the toplevel prints them, but without values: an
   expression's type, and nothing for an item that defines nothing (its
   expectation stays, empty). *)

let _ = List.length [1; 2]
[%%expect.type {|
- : int
|}];;

List.rev [1; 2]
[%%expect.type {|
- : int list
|}]

let () = ignore 0
[%%expect.type {|
|}]

module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]

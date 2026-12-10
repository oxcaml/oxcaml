(* TEST
 oxpect;
*)

open Set.Make(String);;
[%%expect.type {|
|}]

let e = empty;;
[%%expect.error {|
File "_", line 1, characters 8-13:
Error: Unbound value empty
|}]
[%%expect.type {|
|}]

open struct
  let x = singleton "hidden"
end;;
[%%expect.error {|
File "_", line 1, characters 10-19:
Error: Unbound value singleton
|}]
[%%expect.type {|
|}];;

elements (union x (of_list ["a"; "b"]));;
[%%expect.error {|
File "_", line 1, characters 0-8:
Error: Unbound value elements
|}]
[%%expect.type {|
|}]

let f =
  let open Set.Make(Int32) in
  let e2 = empty in
  let open struct
    let y = 3
  end in
  (e, e2, y);;
[%%expect.warn {|
File "_", line 2, characters 6-8:
Warning 26 [unused-var]: unused variable e2.
|}]
[%%expect.error {|
File "_", line 6, characters 3-4:
Error: Unbound value e
|}]
[%%expect.type {|
|}]

module type S = sig
  open Set.Make(Bool)

  type nonrec t = t
end;;
[%%expect.type {|
module type S = sig type nonrec t = Set.Make(Bool).t end
|}]

let hd _ = ();;
[%%expect.type {|
val hd : 'a -> unit
|}]

open (List : sig val map : ('a -> 'b) -> 'a list -> 'b list end);;
[%%expect.type {|
|}]

let l = map succ [0;1;2;3]
[%%expect.error {|
File "_", line 1, characters 8-11:
Error: Unbound value map
Hint:   Did you mean max?
|}]
let () = hd l;;
[%%expect.error {|
File "_", line 1, characters 12-13:
Error: Unbound value l
|}]
[%%expect.type {|
|}]

let y = map succ [];;
[%%expect.error {|
File "_", line 1, characters 8-11:
Error: Unbound value map
Hint:   Did you mean max?
|}]
[%%expect.type {|
|}]

(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

open Set.Make(String);;
[%%expect.type {|
|}]

let e = empty;;
[%%expect.error {|
Line 1, characters 8-13:
1 | let e = empty;;
            ^^^^^
Error: Unbound value "empty"
|}]
[%%expect.type {|
|}]

open struct
  let x = singleton "hidden"
end;;
[%%expect.error {|
Line 2, characters 10-19:
2 |   let x = singleton "hidden"
              ^^^^^^^^^
Error: Unbound value "singleton"
|}]
[%%expect.type {|
|}];;

elements (union x (of_list ["a"; "b"]));;
[%%expect.error {|
Line 1, characters 0-8:
1 | elements (union x (of_list ["a"; "b"]));;
    ^^^^^^^^
Error: Unbound value "elements"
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
[%%expect.error {|
Line 7, characters 3-4:
7 |   (e, e2, y);;
       ^
Error: Unbound value "e"
|}]
[%%expect.warn {|
Line 3, characters 6-8:
3 |   let e2 = empty in
          ^^
Warning 26 [unused-var]: unused variable "e2".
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
Line 1, characters 8-11:
1 | let l = map succ [0;1;2;3]
            ^^^
Error: Unbound value "map"
Hint:   Did you mean "max"?
|}]
let () = hd l;;
[%%expect.error {|
Line 1, characters 12-13:
1 | let () = hd l;;
                ^
Error: Unbound value "l"
|}]
[%%expect.type {|
|}]

let y = map succ [];;
[%%expect.error {|
Line 1, characters 8-11:
1 | let y = map succ [];;
            ^^^
Error: Unbound value "map"
Hint:   Did you mean "max"?
|}]
[%%expect.type {|
|}]

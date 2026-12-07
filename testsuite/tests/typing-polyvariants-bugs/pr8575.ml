(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module A = struct type t = A | B let x = B end;;
[%%expect.type {|

module A : sig type t = A | B val x : t end
|}]

let test () =
  match A.x with
  | A as a -> `A_t a
  | B when false -> `Onoes
  | B -> if Random.bool () then `Onoes else `A_t B;;
[%%expect.type {|
val test : unit -> [> `A_t of A.t | `Onoes ]
|}]

let test () =
  match A.x with
  | B when false -> `Onoes
  | A as a -> `A_t a
  | B -> if Random.bool () then `Onoes else `A_t B;;
[%%expect.type {|
val test : unit -> [> `A_t of A.t | `Onoes ]
|}]

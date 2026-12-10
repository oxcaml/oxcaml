(* TEST
 include stdlib_stable;
 oxpect;
*)

module Or_null = Stdlib_stable.Or_null

[%%expect.error {|
File "_", line 1, characters 17-30:
Error: Unbound module Stdlib_stable
|}]
[%%expect.type {|
|}]

let _ = Or_null.null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.this 3.14

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.value Null ~default:3
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.value (This 5) ~default:3

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.get (This "foo")
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.get (Null)

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.bind Null (fun x -> This (x + 5))
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.bind (This 7) (fun x -> Null)
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.bind (This 3) (fun x -> This (x + 5))

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.map ((+) 5) Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.map ((+) 5) (This 3)

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.fold ~null:3 ~this:((+) 5) Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.fold ~null:3 ~this:((+) 5) (This 9)

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let cell = ref 0
let _ = Or_null.iter ((:=) cell) Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = !cell
let _ = Or_null.iter ((:=) cell)  (This 2)
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = !cell

[%%expect.type {|
- : int
|}]

let _ = Or_null.is_null Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.is_null (This 3)
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.is_this Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.is_this (This "42")

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.equal (=) Null Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.equal (=) (This 5) Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.equal (=) Null (This 8)
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.equal (=) (This 3) (This 3)
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.equal (=) (This 3) (This 5)

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.compare Int.compare Null Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.compare Int.compare (This 5) Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.compare Int.compare Null (This 8)
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.compare Int.compare (This 3) (This 3)
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.compare Int.compare (This 3) (This 5)
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.compare Int.compare (This 5) (This 0)

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.to_result ~null:"null" Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.to_result ~null:"null" (This "this")

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.to_list Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.to_list (This 1.)

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.to_seq Null ()
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.to_seq (This 5.) ()
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Seq.drop 1 (Or_null.to_seq (This 5.)) ()

[%%expect.error {|
File "_", line 1, characters 20-27:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

let _ = Or_null.to_option Null
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.to_option (This 5)
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.of_option None
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
let _ = Or_null.of_option (Some "test")

[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Unbound module Or_null
|}]
[%%expect.type {|
|}]

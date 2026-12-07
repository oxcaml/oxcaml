(* TEST
 include stdlib_stable;
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module Or_null = Stdlib_stable.Or_null

[%%expect.error {|
Line 1, characters 17-30:
1 | module Or_null = Stdlib_stable.Or_null
                     ^^^^^^^^^^^^^
Error: Unbound module "Stdlib_stable"
|}]
[%%expect.type {|
|}]

let _ = Or_null.null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.this 3.14

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.this 3.14
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.value Null ~default:3
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.value Null ~default:3
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.value (This 5) ~default:3

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.value (This 5) ~default:3
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.get (This "foo")
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.get (This "foo")
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.get (Null)

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.get (Null)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.bind Null (fun x -> This (x + 5))
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.bind Null (fun x -> This (x + 5))
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.bind (This 7) (fun x -> Null)
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.bind (This 7) (fun x -> Null)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.bind (This 3) (fun x -> This (x + 5))

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.bind (This 3) (fun x -> This (x + 5))
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.map ((+) 5) Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.map ((+) 5) Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.map ((+) 5) (This 3)

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.map ((+) 5) (This 3)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.fold ~null:3 ~this:((+) 5) Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.fold ~null:3 ~this:((+) 5) Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.fold ~null:3 ~this:((+) 5) (This 9)

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.fold ~null:3 ~this:((+) 5) (This 9)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let cell = ref 0
let _ = Or_null.iter ((:=) cell) Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.iter ((:=) cell) Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = !cell
let _ = Or_null.iter ((:=) cell)  (This 2)
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.iter ((:=) cell)  (This 2)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = !cell

[%%expect.type {|
- : int
|}]

let _ = Or_null.is_null Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.is_null Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.is_null (This 3)
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.is_null (This 3)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.is_this Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.is_this Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.is_this (This "42")

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.is_this (This "42")
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.equal (=) Null Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.equal (=) Null Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.equal (=) (This 5) Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.equal (=) (This 5) Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.equal (=) Null (This 8)
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.equal (=) Null (This 8)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.equal (=) (This 3) (This 3)
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.equal (=) (This 3) (This 3)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.equal (=) (This 3) (This 5)

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.equal (=) (This 3) (This 5)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.compare Int.compare Null Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.compare Int.compare Null Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.compare Int.compare (This 5) Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.compare Int.compare (This 5) Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.compare Int.compare Null (This 8)
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.compare Int.compare Null (This 8)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.compare Int.compare (This 3) (This 3)
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.compare Int.compare (This 3) (This 3)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.compare Int.compare (This 3) (This 5)
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.compare Int.compare (This 3) (This 5)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.compare Int.compare (This 5) (This 0)

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.compare Int.compare (This 5) (This 0)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.to_result ~null:"null" Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.to_result ~null:"null" Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.to_result ~null:"null" (This "this")

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.to_result ~null:"null" (This "this")
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.to_list Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.to_list Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.to_list (This 1.)

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.to_list (This 1.)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.to_seq Null ()
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.to_seq Null ()
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.to_seq (This 5.) ()
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.to_seq (This 5.) ()
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Seq.drop 1 (Or_null.to_seq (This 5.)) ()

[%%expect.error {|
Line 1, characters 20-27:
1 | let _ = Seq.drop 1 (Or_null.to_seq (This 5.)) ()
                        ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

let _ = Or_null.to_option Null
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.to_option Null
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.to_option (This 5)
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.to_option (This 5)
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.of_option None
[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.of_option None
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
let _ = Or_null.of_option (Some "test")

[%%expect.error {|
Line 1, characters 8-15:
1 | let _ = Or_null.of_option (Some "test")
            ^^^^^^^
Error: Unbound module "Or_null"
|}]
[%%expect.type {|
|}]

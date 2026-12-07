(* TEST
 include stdlib_stable;
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module Or_null = Stdlib_stable.Or_null
[%%expect.type {|
module Or_null = Stdlib_stable.Or_null
|}]

let _ = Or_null.null
let _ = Or_null.this 3.14
[%%expect.type {|
- : 'a Or_null.t
- : float Or_null.t
|}]

let _ = Or_null.value Null ~default:3
let _ = Or_null.value (This 5) ~default:3
[%%expect.type {|
- : int
- : int
|}]

let _ = Or_null.get (This "foo")
let _ = Or_null.get (Null)
[%%expect.type {|
- : string
- : 'a
|}]

let _ = Or_null.bind Null (fun x -> This (x + 5))
let _ = Or_null.bind (This 7) (fun x -> Null)
let _ = Or_null.bind (This 3) (fun x -> This (x + 5))
[%%expect.type {|
- : int or_null
- : 'a or_null
- : int or_null
|}]

let _ = Or_null.map ((+) 5) Null
let _ = Or_null.map ((+) 5) (This 3)
[%%expect.type {|
- : int or_null
- : int or_null
|}]

let _ = Or_null.fold ~null:3 ~this:((+) 5) Null
let _ = Or_null.fold ~null:3 ~this:((+) 5) (This 9)
[%%expect.type {|
- : int
- : int
|}]

let cell = ref 0
let _ = Or_null.iter ((:=) cell) Null
let _ = !cell
let _ = Or_null.iter ((:=) cell)  (This 2)
let _ = !cell
[%%expect.type {|
val cell : int ref
- : unit
- : int
- : unit
- : int
|}]

let _ = Or_null.is_null Null
let _ = Or_null.is_null (This 3)
let _ = Or_null.is_this Null
let _ = Or_null.is_this (This "42")
[%%expect.type {|
- : bool
- : bool
- : bool
- : bool
|}]

let _ = Or_null.equal (=) Null Null
let _ = Or_null.equal (=) (This 5) Null
let _ = Or_null.equal (=) Null (This 8)
let _ = Or_null.equal (=) (This 3) (This 3)
let _ = Or_null.equal (=) (This 3) (This 5)
[%%expect.type {|
- : bool
- : bool
- : bool
- : bool
- : bool
|}]

let _ = Or_null.compare Int.compare Null Null
let _ = Or_null.compare Int.compare (This 5) Null
let _ = Or_null.compare Int.compare Null (This 8)
let _ = Or_null.compare Int.compare (This 3) (This 3)
let _ = Or_null.compare Int.compare (This 3) (This 5)
let _ = Or_null.compare Int.compare (This 5) (This 0)
[%%expect.type {|
- : int
- : int
- : int
- : int
- : int
- : int
|}]

let _ = Or_null.to_result ~null:"null" Null
let _ = Or_null.to_result ~null:"null" (This "this")
[%%expect.type {|
- : ('a, string) result
- : (string, string) result
|}]

let _ = Or_null.to_list Null
let _ = Or_null.to_list (This 1.)
[%%expect.type {|
- : 'a list
- : float list
|}]

let _ = Or_null.to_seq Null ()
let _ = Or_null.to_seq (This 5.) ()
let _ = Seq.drop 1 (Or_null.to_seq (This 5.)) ()
[%%expect.type {|
- : 'a Seq.node
- : float Seq.node
- : float Seq.node
|}]

let _ = Or_null.to_option Null
let _ = Or_null.to_option (This 5)
let _ = Or_null.of_option None
let _ = Or_null.of_option (Some "test")
[%%expect.type {|
- : 'a option
- : int option
- : 'a Or_null.t
- : string Or_null.t
|}]

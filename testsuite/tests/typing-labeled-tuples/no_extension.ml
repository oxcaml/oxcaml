(* TEST
   flags = "-extension-universe no_extensions";
   oxpect;
*)

(* Labeled tuples were added upstream in 5.4, so all this should now work
   without extensions. *)
type t = x:int * y:string
let f x y = ~x, ~y
let x = ~x:5, ~y:"hi"
let f x y = ~(x : int), ~(y : string)
let f (~x, ~y) = x, y
let f (~x:_, ~y:_) = ()
let f (~(x:int), ~(y:string)) = x, y
let (_ : x : int * y : string) = assert false

[%%expect.output {|
Fatal error: exception Assert_failure("<phrase_7>", 0, 33)
[Process exit 2]
|}]
[%%expect.type {|
- : x:int * y:string
|}]

let (_ : ('a -> x : int * y : string) -> 'b) = assert false

[%%expect.type {|
- : ('a -> x:int * y:string) -> 'b
|}]

let f ((x, ..) : (int * string * float)) = x
let f ((x, y, ..) : (int * string * float)) = x, y

[%%expect.type {|
val f : int * string * float -> int * string
|}]

(* However, upstream rejected _repeated_ labels, so these tests are adapted to
   use two identical labels which should require extensions. *)

type t = x:int * x:string

[%%expect.error {|
File "_", line 1, characters 9-25:
Error: This tuple type has two labels named x
|}]
[%%expect.type {|
|}]

let f x y = ~x, ~x:y

[%%expect.error {|
File "_", line 1, characters 12-20:
Error: This tuple expression has two labels named x
|}]
[%%expect.type {|
|}]

let x = ~x:5, ~x:"hi"

[%%expect.error {|
File "_", line 1, characters 8-21:
Error: This tuple expression has two labels named x
|}]
[%%expect.type {|
|}]

let f x y = ~(x : int), ~x:(y : string)

[%%expect.error {|
File "_", line 1, characters 12-39:
Error: This tuple expression has two labels named x
|}]
[%%expect.type {|
|}]

let f (~x, ~x:y) = x, y

[%%expect.error {|
File "_", line 1, characters 6-16:
Error: This tuple pattern has two labels named x
|}]
[%%expect.type {|
|}]

let f (~x:_, ~x:_) = ()

[%%expect.error {|
File "_", line 1, characters 6-18:
Error: This tuple pattern has two labels named x
|}]
[%%expect.type {|
|}]

let f (~(x:int), ~x:(y:string)) = x, y

[%%expect.error {|
File "_", line 1, characters 6-31:
Error: This tuple pattern has two labels named x
|}]
[%%expect.type {|
|}]

let (_ : x : int * x : string) = assert false

[%%expect.error {|
File "_", line 1, characters 9-29:
Error: This tuple type has two labels named x
|}]
[%%expect.type {|
|}]

let (_ : ('a -> x : int * x : string) -> 'b) = assert false

[%%expect.error {|
File "_", line 1, characters 16-36:
Error: This tuple type has two labels named x
|}]
[%%expect.type {|
|}]

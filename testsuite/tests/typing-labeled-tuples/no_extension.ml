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
Fatal error: exception Assert_failure("", 8, 33)
[Process exit 2]
|}]
[%%expect.type {|
type t = x:int * y:string
val f : 'a -> ('b -> x:'a * y:'b) @ local
val x : x:int * y:string
val f : int -> (string -> x:int * y:string) @ local
val f : (x:'a * y:'b) -> 'a * 'b
val f : (x:'a * y:'b) -> unit
val f : (x:int * y:string) -> int * string
- : x:int * y:string
|}]

let (_ : ('a -> x : int * y : string) -> 'b) = assert false

[%%expect.type {|
- : ('a -> x:int * y:string) -> 'b
|}]

let f ((x, ..) : (int * string * float)) = x
let f ((x, y, ..) : (int * string * float)) = x, y

[%%expect.type {|
val f : int * string * float -> int
val f : int * string * float -> int * string
|}]

(* However, upstream rejected _repeated_ labels, so these tests are adapted to
   use two identical labels which should require extensions. *)

type t = x:int * x:string

[%%expect.error {|
Line 1, characters 9-25:
1 | type t = x:int * x:string
             ^^^^^^^^^^^^^^^^
Error: This tuple type has two labels named "x"
|}]
[%%expect.type {|
|}]

let f x y = ~x, ~x:y

[%%expect.error {|
Line 1, characters 12-20:
1 | let f x y = ~x, ~x:y
                ^^^^^^^^
Error: This tuple expression has two labels named "x"
|}]
[%%expect.type {|
|}]

let x = ~x:5, ~x:"hi"

[%%expect.error {|
Line 1, characters 8-21:
1 | let x = ~x:5, ~x:"hi"
            ^^^^^^^^^^^^^
Error: This tuple expression has two labels named "x"
|}]
[%%expect.type {|
|}]

let f x y = ~(x : int), ~x:(y : string)

[%%expect.error {|
Line 1, characters 12-39:
1 | let f x y = ~(x : int), ~x:(y : string)
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This tuple expression has two labels named "x"
|}]
[%%expect.type {|
|}]

let f (~x, ~x:y) = x, y

[%%expect.error {|
Line 1, characters 6-16:
1 | let f (~x, ~x:y) = x, y
          ^^^^^^^^^^
Error: This tuple pattern has two labels named "x"
|}]
[%%expect.type {|
|}]

let f (~x:_, ~x:_) = ()

[%%expect.error {|
Line 1, characters 6-18:
1 | let f (~x:_, ~x:_) = ()
          ^^^^^^^^^^^^
Error: This tuple pattern has two labels named "x"
|}]
[%%expect.type {|
|}]

let f (~(x:int), ~x:(y:string)) = x, y

[%%expect.error {|
Line 1, characters 6-31:
1 | let f (~(x:int), ~x:(y:string)) = x, y
          ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This tuple pattern has two labels named "x"
|}]
[%%expect.type {|
|}]

let (_ : x : int * x : string) = assert false

[%%expect.error {|
Line 1, characters 9-29:
1 | let (_ : x : int * x : string) = assert false
             ^^^^^^^^^^^^^^^^^^^^
Error: This tuple type has two labels named "x"
|}]
[%%expect.type {|
|}]

let (_ : ('a -> x : int * x : string) -> 'b) = assert false

[%%expect.error {|
Line 1, characters 16-36:
1 | let (_ : ('a -> x : int * x : string) -> 'b) = assert false
                    ^^^^^^^^^^^^^^^^^^^^
Error: This tuple type has two labels named "x"
|}]
[%%expect.type {|
|}]

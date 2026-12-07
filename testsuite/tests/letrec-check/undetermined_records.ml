(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* Recursive bindings of records and variants containing [any] *)

type ('a : any) t = { v : 'a; mutable next : 'a t option }
type r = { back : r t }
[%%expect.type {|

type ('a : any) t = { v : 'a; mutable next : 'a t option; }
type r = { back : r t; }
|}];;

let rec x = { v = 1; next = Some x }
[%%expect.type {|
val x : int t
|}];;

let rec a = { back = b }
and b = { v = a; next = None }
[%%expect.type {|
val a : r
val b : r t
|}];;

type ('a : any) w = A of 'a * 'a w option
[%%expect.type {|
type ('a : any) w = A of 'a * 'a w option
|}];;

let rec y = A (1, Some y)
[%%expect.type {|
val y : int w
|}];;

type q = { unwrap : q w }
[%%expect.type {|
type q = { unwrap : q w; }
|}];;

let rec c = { unwrap = d }
and d = A (c, None)
[%%expect.type {|
val c : q
val d : q w
|}];;

type ('a : any) opt = N | S of 'a
type tree = { left : tree opt; right : tree opt; data : int }
let rec leaf = { left = S leaf; right = S leaf; data = 42 }
[%%expect.type {|
type ('a : any) opt = N | S of 'a
type tree = { left : tree opt; right : tree opt; data : int; }
val leaf : tree
|}];;

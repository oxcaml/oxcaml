(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type ('a, 'b) eq = Refl : ('a, 'a) eq

type empty = (int, string) eq

type ('a, 'b) t = Left : 'a -> ('a, 'b) t | Right : 'b -> ('a, 'b) t;;
[%%expect.type {|

type ('a, 'b) eq = Refl : ('a, 'a) eq
type empty = (int, string) eq
type ('a, 'b) t = Left : 'a -> ('a, 'b) t | Right : 'b -> ('a, 'b) t
|}]

let f1 x =
  match x with
  | (None : empty option) -> ()
;;
[%%expect.type {|
val f1 : empty option -> unit
|}]

let f2 () =
  match None with
  | (None : empty option) -> ()
;;
[%%expect.type {|
val f2 : unit -> unit
|}]

let f3 () =
  let x = None in
  match x with
  | (None : empty option) -> ()
;;
[%%expect.type {|
val f3 : unit -> unit
|}]

let f1' x =
  match x with
  | (None : empty option) -> ()
  | Some _ -> .
;;
[%%expect.type {|
val f1' : empty option -> unit
|}]

let f2' () =
  match None with
  | (None : empty option) -> ()
  | Some _ -> .
;;
[%%expect.type {|
val f2' : unit -> unit
|}]

let f3' () =
  let x = None in
  match x with
  | (None : empty option) -> ()
  | Some _ -> .
;;
[%%expect.type {|
val f3' : unit -> unit
|}]


let (Left () : (unit, empty) t) = Left ();;
[%%expect.type {|

|}]

let f () =
  let Left () = (Left () : (unit, empty) t) in
  ()
;;
[%%expect.type {|
val f : unit -> unit
|}]

let f () =
  let (Left () : (unit, empty) t) = Left () in
  ()
;;
[%%expect.type {|
val f : unit -> unit
|}]

let f () =
  match (Left () : (unit, empty) t) with
  | Left () -> ()
;;
[%%expect.type {|
val f : unit -> unit
|}]

let f () =
  match (Left () : (unit, empty) t) with
  | Left () -> ()
  | Right _ -> .
;;
[%%expect.type {|
val f : unit -> unit
|}]

let f () =
  match Left () with
  | (Left () : (unit, empty) t) -> ()
;;
[%%expect.type {|
val f : unit -> unit
|}]

let f () =
  match Left () with
  | (Left () : (unit, empty) t) -> ()
  | (Right _ : (unit, empty) t) -> .
;;
[%%expect.type {|
val f : unit -> unit
|}]

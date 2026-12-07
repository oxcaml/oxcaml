(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)

(* Ignore OCAMLRUNPARAM=b to be reproducible *)
Printexc.record_backtrace false;;
[%%expect.type {|
- : unit
|}]

let _ = Array.get;;
[%%expect.type {|
- : 'a array -> int -> 'a
|}]

let _ = Array.get [||];;
[%%expect.warn {|
File "_", line 1, characters 8-22:
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
- : int -> 'a
|}]

let () = ignore Array.get;;
[%%expect.type {|
|}]

let () = ignore (Array.get [||]);;
[%%expect.warn {|
File "_", line 1, characters 16-32:
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
|}]


let _ = if true then Array.get else (fun _ _ -> 12);;
[%%expect.type {|
- : int array -> (int -> int) @ local
|}]

let _ = if true then Array.get [||] else (fun _ -> 12);;
[%%expect.warn {|
File "_", line 1, characters 21-35:
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
- : int -> int
|}]

let _ = (if true then Array.get [||] else (fun _ -> 12) : _ -> _);;
[%%expect.type {|
- : int -> int
|}]

type t = {r: int -> int -> int}

let f x = let _ = x.r in ();;
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
|}]
[%%expect.type {|
val f : t -> unit
|}]

let f x = let _ = x.r 1 in ();;
[%%expect.warn {|
File "_", line 1, characters 18-23:
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
|}]
[%%expect.type {|
val f : t -> unit
|}]

let f a b = a + b;;
match f 42 with
| _ -> ();;
[%%expect.warn {|
File "_", line 1, characters 6-10:
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
- : unit
|}]

let f a b = a + b;;
match f 42 with
| _ -> ()
| exception _ -> ();;
[%%expect.warn {|
File "_", line 1, characters 6-10:
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
- : unit
|}]

let f a b = a + b;;
match f 42 with
| x -> ignore (x 34);;
[%%expect.type {|
- : unit
|}]


let f a b = a + b;;
match (f 42 : _) with
| _ -> ();;
[%%expect.type {|
- : unit
|}]

let _ = (raise Exit) 3;;
[%%expect.warn {|
File "_", line 1, characters 21-22:
Warning 20 [ignored-extra-argument]: this argument will not be used by the function.
|}]
[%%expect.output {|
Fatal error: exception Stdlib.Exit
[Process exit 2]
|}]
[%%expect.type {|
- : 'a
|}]

let f a b = a + b;;
[%%expect.type {|
val f : int -> int -> int
|}]
let g x = x + 1
let _ = g (f 1);;
[%%expect.error {|
File "_", line 1, characters 10-15:
Error: This expression has type int -> int
       but an expression was expected of type int
Hint: This function application is partial, maybe some arguments are missing.
|}]
[%%expect.type {|
|}]

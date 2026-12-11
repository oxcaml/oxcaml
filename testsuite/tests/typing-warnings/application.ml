(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)
(* [Some (f ())], or [None] after printing the exception that [f ()]
   raises, as the toplevel would, so that the items after it run too *)
let catch f =
  match f () with
  | x -> Some x
  | exception e ->
     Printf.printf "Exception: %s.\n" (Printexc.to_string e);
     None
[%%expect.type {|
val catch : (unit -> 'a) -> 'a option
|}];;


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
Line 1, characters 8-22:
1 | let _ = Array.get [||];;
            ^^^^^^^^^^^^^^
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
Line 1, characters 16-32:
1 | let () = ignore (Array.get [||]);;
                    ^^^^^^^^^^^^^^^^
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
Line 1, characters 21-35:
1 | let _ = if true then Array.get [||] else (fun _ -> 12);;
                         ^^^^^^^^^^^^^^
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
Line 3, characters 4-5:
3 | let f x = let _ = x.r in ();;
        ^
Warning 32 [unused-value-declaration]: unused value "f".
|}]
[%%expect.type {|
type t = { r : int -> int -> int; }
val f : t -> unit
|}]

let f x = let _ = x.r 1 in ();;
[%%expect.warn {|
Line 1, characters 18-23:
1 | let f x = let _ = x.r 1 in ();;
                      ^^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.

Line 1, characters 4-5:
1 | let f x = let _ = x.r 1 in ();;
        ^
Warning 32 [unused-value-declaration]: unused value "f".
|}]
[%%expect.type {|
val f : t -> unit
|}]

let f a b = a + b;;
match f 42 with
| _ -> ();;
[%%expect.warn {|
Line 2, characters 6-10:
2 | match f 42 with
          ^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
val f : int -> (int -> int) @ local
- : unit
|}]

let f a b = a + b;;
match f 42 with
| _ -> ()
| exception _ -> ();;
[%%expect.warn {|
Line 2, characters 6-10:
2 | match f 42 with
          ^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
val f : int -> (int -> int) @ local
- : unit
|}]

let f a b = a + b;;
match f 42 with
| x -> ignore (x 34);;
[%%expect.type {|
val f : int -> (int -> int) @ local
- : unit
|}]


let f a b = a + b;;
match (f 42 : _) with
| _ -> ();;
[%%expect.type {|
val f : int -> (int -> int) @ local
- : unit
|}]

let _ = catch @@ fun () -> (raise Exit) 3;;
[%%expect.warn {|
Line 1, characters 40-41:
1 | let _ = catch @@ fun () -> (raise Exit) 3;;
                                            ^
Warning 20 [ignored-extra-argument]: this argument will not be used by the function.
|}]
[%%expect.output {|
Exception: Stdlib.Exit.
|}]
[%%expect.type {|
- : 'a option
|}]

let f a b = a + b;;
[%%expect.type {|
val f : int -> int -> int
|}]
let g x = x + 1
let _ = g (f 1);;
[%%expect.error {|
Line 2, characters 10-15:
2 | let _ = g (f 1);;
              ^^^^^
Error: This expression has type "int -> int"
       but an expression was expected of type "int"
Hint: This function application is partial, maybe some arguments are missing.
|}]
[%%expect.type {|
val g : int -> int
|}]

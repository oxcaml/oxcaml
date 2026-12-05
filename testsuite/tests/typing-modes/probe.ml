(* TEST
    expect;
*)

(* probe can refer to local,nonportable,once values *)

let f (x @ local nonportable once) =
    [%probe "a" (let _ = x in ())]
[%%expect{|
val f : 'a @ local once -> unit = <fun>
|}]

(* probe cannot use mutable variables bound outside it *)

let f () =
  let mutable x = 0 in
  [%probe "a" (x <- 1)];
  x
[%%expect{|
Line 3, characters 14-22:
3 |   [%probe "a" (x <- 1)];
                  ^^^^^^^^
Error: Mutable variable cannot be used inside a probe (at line 3, characters 2-23).
|}]

let f () =
  let mutable x = 0 in
  [%probe "a" (print_int x)];
  x <- 1
[%%expect{|
Line 3, characters 25-26:
3 |   [%probe "a" (print_int x)];
                             ^
Error: Mutable variable cannot be used inside a probe (at line 3, characters 2-28).
|}]

(* probe can use its own mutable variables *)

let f () =
  [%probe "a" (let mutable x = 0 in x <- x + 1; print_int x)]
[%%expect{|
val f : unit -> unit = <fun>
|}]

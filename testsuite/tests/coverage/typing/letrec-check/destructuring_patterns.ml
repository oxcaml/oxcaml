(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/letrec-check/destructuring_patterns.ml, an expect test. *)

(* Binding a value with a pattern that inspects it dereferences the value,
   so a recursive definition can't bind (even a function of) the variable
   being defined with such a pattern. Patterns that don't inspect the value
   only guard it. *)

let rec x = let _ = ((fun () -> List.length x), 1) in [1]
[%%expect.type {|
val x : int list
|}]


let rec x = let (_ as _p) = ((fun () -> List.length x), 1) in [1]
[%%expect.type {|
val x : int list
|}]


let rec x = let (_ | _) = (fun () -> List.length x) in [1]
[%%expect.type {|
val x : int list
|}]


let rec x = let (_, _) = ((fun () -> List.length x), 1) in [1]
[%%expect.error {|
File "_", line 1, characters 12-62:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = let ((_, _) as _p) = ((fun () -> List.length x), 1) in [1]
[%%expect.error {|
File "_", line 1, characters 12-70:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = let #(_, _) = #((fun () -> List.length x), 1) in [1]
[%%expect.error {|
File "_", line 1, characters 12-64:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = let #() = (let _ = fun () -> List.length x in #()) in [1]
[%%expect.error {|
File "_", line 1, characters 12-69:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* An or-pattern inspects the value if one of its sides does. *)
let rec x =
  let (#true | #false) = (let _ = fun () -> List.length x in #true) in [1]
[%%expect.error {|
File "_", line 1, characters 2-74:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = let ([| _ |] | _) = [| fun () -> List.length x |] in [1]
[%%expect.error {|
File "_", line 1, characters 12-68:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


type r = { f : unit -> int }
[%%expect.type {|
type r = { f : unit -> int; }
|}]
let rec x = let { f = _ } = { f = fun () -> List.length x } in [1]
[%%expect.error {|
File "_", line 1, characters 12-66:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


type u = #{ u1 : unit -> int; u2 : int }
[%%expect.type {|
type u = #{ u1 : unit -> int; u2 : int; }
|}]
let rec x =
  let #{ u1 = _; u2 = _ } = #{ u1 = (fun () -> List.length x); u2 = 1 } in [1]
[%%expect.error {|
File "_", line 1, characters 2-78:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = let (lazy _) = lazy (fun () -> List.length x) in [1]
[%%expect.error {|
File "_", line 1, characters 12-64:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


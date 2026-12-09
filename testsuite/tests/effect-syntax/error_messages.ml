(* TEST
  flags += "-keywords 5.3";
  oxpect;
*)

type _ eff += A: 'a -> int eff
[%%expect.type {|
type _ eff += A : 'a -> int eff
|}]

let () = match () with
  | () -> ()
  | effect A k, k -> ()
[%%expect.error {|
File "_", line 2, characters 13-14:
Error: Variable k is bound several times in this matching
|}]
[%%expect.type {|
|}]

let () = match () with
  | () -> raise Not_found
  | effect A _, k -> k
[%%expect.error {|
File "_", line 2, characters 21-22:
Error: The value k has type (%eff, unit) continuation
       but an expression was expected of type unit
|}]
[%%expect.type {|
|}]

let () = match () with
  | () -> ()
  | effect A, [k] -> ()
[%%expect.error {|
File "_", line 2, characters 14-17:
Error: Invalid continuation pattern: only variables and _ are allowed .
|}]
[%%expect.type {|
|}]

let () = match [] with
  | _ -> ()
  | [effect A, k] -> ()
[%%expect.error {|
File "_", line 2, characters 5-16:
Error: Effect patterns must be at the top level of a match case.
|}]
[%%expect.type {|
|}]

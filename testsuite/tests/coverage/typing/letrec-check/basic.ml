(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-check/basic.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let rec x =
  for i = y to 10 do
    ()
  done
and y = 0
[%%expect.error {|
File "_", lines 1-3, characters 2-6:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;

let rec x =
  while false do
    let y = x in ignore y
  done
and y = x; ()
[%%expect.error {|
File "_", lines 1-3, characters 2-6:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;

let rec x = assert y and y = true
[%%expect.error {|
File "_", line 1, characters 12-20:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;

(* Recursively constructing arrays of known non-float type is permitted *)
let rec deep_cycle : [`Tuple of [`Shared of 'a] array] as 'a
  = `Tuple [| `Shared deep_cycle |]
[%%expect.type {|
val deep_cycle : [ `Tuple of [ `Shared of 'a ] array ] as 'a
|}]
;;

(* The builtin Stdlib.ref is currently treated as a constructor.
   Other functions of the same name should not be so treated. *)
let _ =
  let module Stdlib =
  struct
    let ref _ = assert false
  end in
  let rec x = Stdlib.ref y
  and y = fun () -> ignore x
  in (x, y)
[%%expect.error {|
File "_", line 5, characters 14-26:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;
;;

let rec x =
  match let _ = y in raise Not_found with
    _ -> "x"
  | exception Not_found -> "z"
and y = match x with
  z -> ("y", z)
[%%expect.error {|
File "_", lines 1-3, characters 2-30:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;

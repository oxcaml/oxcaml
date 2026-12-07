(* TEST
 oxpect;
*)

let rec x = (x; ());;
[%%expect.type {|
val x : unit
|}];;

let rec x = "x";;
[%%expect.type {|
val x : string
|}];;

let rec x = let x = () in x;;
[%%expect.type {|
val x : unit
|}];;

let rec x = let y = (x; ()) in y;;
[%%expect.type {|
val x : unit
|}];;

let rec x = let y = () in x;;
[%%expect.error {|
File "_", line 1, characters 12-27:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.warn {|
File "_", line 1, characters 16-17:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.type {|
|}];;

let rec x = [y]
and y = let x = () in x;;
[%%expect.type {|
val x : unit list
val y : unit
|}];;

let rec x = [y]
and y = let rec x = () in x;;
[%%expect.type {|
val x : unit list
val y : unit
|}];;

let rec x =
  let a = x in
  fun () -> a ()
and y =
  [x];;
[%%expect.type {|
val x : unit -> 'a
val y : (unit -> 'a) list
|}];;

let rec x = [|y|] and y = 0;;
[%%expect.type {|
val x : int array
val y : int
|}];;


let rec x = (y, y)
and y = fun () -> ignore x;;
[%%expect.type {|
val x : (unit -> unit) * (unit -> unit)
val y : unit -> unit
|}];;

let rec x = Some y
and y = fun () -> ignore x
;;
[%%expect.type {|
val x : (unit -> unit) option
val y : unit -> unit
|}];;

let rec x = ignore x;;
[%%expect.error {|
File "_", line 1, characters 12-20:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = y 0 and y _ = ();;
[%%expect.error {|
File "_", line 1, characters 12-15:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec b = if b then true else false;;
[%%expect.error {|
File "_", line 1, characters 12-37:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = function
    Some _ -> ignore (y [])
  | None -> ignore (y [])
and y = function
    [] -> ignore (x None)
  | _ :: _ -> ignore (x None)
    ;;
[%%expect.type {|
val x : 'a option -> unit
val y : 'a list -> unit
|}];;

(* used to be accepted, see PR#7696 *)
let rec x = { x with contents = 3 }  [@ocaml.warning "-23"];;
[%%expect.error {|
File "_", line 1, characters 12-35:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

(* this is rejected as `c` will be dereferenced during the copy,
   and is not yet fully defined *)
let rec c = { c with Complex.re = 1.0 };;
[%%expect.error {|
File "_", line 1, characters 12-39:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = `A y
and y = fun () -> ignore x
;;
[%%expect.type {|
val x : [> `A of unit -> unit ]
val y : unit -> unit
|}];;

let rec x = { contents = y }
and y = fun () -> ignore x;;
[%%expect.type {|
val x : (unit -> unit) ref
val y : unit -> unit
|}];;

let r = ref (fun () -> ())
let rec x = fun () -> r := x;;
[%%expect.type {|
val x : unit -> unit
|}];;

let rec x = fun () -> y.contents and y = { contents = 3 };;
[%%expect.type {|
val x : unit -> int
val y : int ref
|}];;

let r = ref ()
let rec x = r := x;;
[%%expect.error {|
File "_", line 1, characters 12-18:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x =
  for i = 0 to 1 do
    let z = y in ignore z
  done
and y = x; ();;
[%%expect.error {|
File "_", lines 1-3, characters 2-6:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x =
  for i = 0 to y do
    ()
  done
and y = 10;;
[%%expect.error {|
File "_", lines 1-3, characters 2-6:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x =
  for i = y to 10 do
    ()
  done
and y = 0;;
[%%expect.error {|
File "_", lines 1-3, characters 2-6:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x =
  while false do
    let y = x in ignore y
  done
and y = x; ();;
[%%expect.error {|
File "_", lines 1-3, characters 2-6:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x =
  while y do
    ()
  done
and y = false;;
[%%expect.error {|
File "_", lines 1-3, characters 2-6:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x =
  while y do
    let y = x in ignore y
  done
and y = false;;
[%%expect.error {|
File "_", lines 1-3, characters 2-6:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;



let rec x = y.contents and y = { contents = 3 };;
[%%expect.error {|
File "_", line 1, characters 12-22:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = assert y and y = true;;
[%%expect.error {|
File "_", line 1, characters 12-20:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

(* Recursively constructing arrays of known non-float type is permitted *)
let rec deep_cycle : [`Tuple of [`Shared of 'a] array] as 'a
  = `Tuple [| `Shared deep_cycle |];;
[%%expect.type {|
val deep_cycle : [ `Tuple of [ `Shared of 'a ] array ] as 'a
|}];;

(* Constructing float arrays was disallowed altogether at one point
   by an overzealous check.  Constructing float arrays in recursive
   bindings is fine when they don't partake in the recursion. *)
let rec _x = let _ = [| 1.0 |] in 1. in ();;
[%%expect.type {|
- : unit
|}];;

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
;;
[%%expect.error {|
File "_", line 5, characters 14-26:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

(* An example, from Leo White, of let rec bindings that allocate
   values of unknown size *)
let foo p x =
  let rec f =
    if p then (fun y -> x + g y) else (fun y -> g y)
  and g =
    if not p then (fun y -> x - f y) else (fun y -> f y)
  in
  (f, g)
;;
[%%expect.error {|
File "_", line 2, characters 4-52:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x =
  match let _ = y in raise Not_found with
    _ -> "x"
  | exception Not_found -> "z"
and y = match x with
  z -> ("y", z);;
[%%expect.error {|
File "_", lines 1-3, characters 2-30:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;


(* To compute the dependencies of mutually-recursive bindings,
   transitive dependencies must be taken into account.

   The example below was causing a segfault in 4.08+dev.
*)
let rec wrong =
  (* x depends on y,
     and y depends on wrong,
     so it is important to notice that x transitively depends on wrong;

     an earlier version of our letrec analysis would only report that
     y depends on wrong, which seems safe as y is not used in the
     body.
  *)
  let rec x = ref y
  and y = ref wrong
  in ref ("foo" ^ ! ! !x);;
[%%expect.error {|
File "_", lines 9-11, characters 2-25:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}]

(* in this case, x does not depend on y, so everything is fine *)
let rec okay =
  let rec x = ref "bar"
  and _y = ref okay in
  ref ("foo" ^ ! x);;
[%%expect.type {|
val okay : string ref
|}]

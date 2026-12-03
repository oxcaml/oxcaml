(* TEST
  oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unique/borrow_regions.ml, an expect test. *)

(* How the uses of a value combine with the regions where it is borrowed. *)

let unique_use (_x @ unique) = ()
[%%expect.type {|
val unique_use : 'a @ unique -> unit
|}]
let aliased_use x = ignore x
[%%expect.type {|
val aliased_use : 'a -> unit
|}]
type r = { f : int; g : string }
[%%expect.type {|
type r = { f : int; g : string; }
|}]


(* Using a value as aliased while it is borrowed is allowed, with a warning:
   reading a field, or matching on an array (which aliases it). *)
let foo (r @ unique) =
  let _y = borrow_ r in
  ignore r.g
[%%expect.warn {|
File "_", line 2, characters 9-12:
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.type {|
val foo : r @ unique -> unit
|}]


(* Also when only a field is borrowed. *)
let foo (r : r) = let _y = borrow_ r.g in ignore r.g
[%%expect.warn {|
File "_", line 1, characters 49-52:
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.type {|
val foo : r -> unit
|}]


let foo () =
  let x = [| 1 |] in
  let _y = borrow_ x in
  match x with [| _ |] -> () | _ -> ()
[%%expect.warn {|
File "_", line 3, characters 15-22:
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.type {|
val foo : unit -> unit
|}]


(* A borrow in one branch does not prevent a unique use in the other. *)
let foo c (x @ unique) =
  if c then (let _ = borrow_ x in ()) else unique_use x
[%%expect.type {|
val foo : bool -> ('a @ unique -> unit) @ local
|}]


(* Borrow regions in parallel with each other, or with aliased uses, are
   fine. *)
let foo x = ((let _ = borrow_ x in ()), (let _ = borrow_ x in ()))
[%%expect.type {|
val foo : 'a -> unit * unit
|}]


let foo (r : r) = ((let _ = borrow_ r in ()), r.f)
[%%expect.type {|
val foo : r -> unit * int
|}]


let foo x = ((let _ = borrow_ x in ()), (match x with [| |] -> () | _ -> ()))
[%%expect.type {|
val foo : 'a array -> unit * unit
|}]


let foo x = ((let _ = borrow_ x in ()), aliased_use x)
[%%expect.type {|
val foo : 'a -> unit * unit
|}]


(* But a unique use in parallel with a borrow is not. *)
let foo (x @ unique) = ((let _ = borrow_ x in ()), unique_use x)
[%%expect.error {|
File "_", line 1, characters 62-63:
Error: This value is used here as unique, but it is also being borrowed at:
File "_", line 1, characters 33-42:
  
|}]


(* Aliased uses before a borrow are fine. *)
let foo (r : r) = ignore r.f; let _ = borrow_ r in ()
[%%expect.type {|
val foo : r -> unit
|}]


let foo x = (match x with [| |] -> () | _ -> ()); let _ = borrow_ x in ()
[%%expect.type {|
val foo : ('a : value_maybe_null). 'a array -> unit
|}]


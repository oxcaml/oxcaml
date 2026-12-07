(* TEST
   flags += "-extension-universe alpha ";
   flags += "-dlambda -dcanonical-ids ";
   flags += "-no-extension mode_polymorphism_alpha";
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* This file tests the lambda code that is generated for projections out of unique values.
   We need to ensure that if an allocation is used uniquely, all projections out of
   this allocation happen before the unique use and are not pushed down beyond that point.
*)

type record = { x : string; y : string @@ many aliased }
[%%expect.type {|

type record = { x : string; y : string @@ many aliased; }
|}]

let aliased_use (x @ aliased global) = x
[%%expect.type {|
val aliased_use : 'a -> 'a
|}]

let unique_use (x @ unique global) = x
[%%expect.type {|
val unique_use : 'a @ unique -> 'a
|}]

(* This output is fine with overwriting: The [r.y] is not pushed down. *)
let proj_aliased r =
  let y = r.y in
  let r = aliased_use r in
  (r, y)
[%%expect.type {|
val proj_aliased : record -> record * string
|}]

let proj_unique r =
  let y = r.y in
  let r = unique_use r in
  (r, y)
[%%expect.type {|
val proj_unique : record @ unique -> record * string
|}]

(* This output would be unsound if [aliased_use] was able to overwrite [r]
   because the [field_imm 1 r] read happens after calling [aliased_use]. *)
let match_aliased r =
  match r with
  | { y } ->
    let r = aliased_use r in
    (r, y)
[%%expect.type {|
val match_aliased : record -> record * string
|}]

(* This is sound since we bind [y] before the [unique_use] *)
let match_unique r =
  match r with
  | { y } ->
    let r = unique_use r in
    (r, y)
[%%expect.type {|
val match_unique : record @ unique -> record * string
|}]

(* Similarly, this would be unsound since Lambda performs a mini ANF pass. *)
let match_mini_anf_aliased r =
  let y, _ =
    match r with
    | { y } -> (y, 1)
  in
  let r = aliased_use r in
  (r, y)
[%%expect.type {|
val match_mini_anf_aliased : record -> record * string
|}]

(* This is sound since we bind [y] before the [unique_use] *)
let match_mini_anf_unique r =
  let y, _ =
    match r with
    | { y } -> (y, 1)
  in
  let r = unique_use r in
  (r, y)
[%%expect.type {|
val match_mini_anf_unique : record @ unique -> record * string
|}]

let match_anf_aliased r =
  let y, _ =
    match r with
    | { y } when y == "" -> (y, 0)
    | { y } -> (y, 1)
  in
  let r = aliased_use r in
  (r, y)
[%%expect.type {|
val match_anf_aliased : record -> record * string
|}]

(* This is sound since we bind [y] using [field_mut] *)
let match_anf_unique r =
  let y, _ =
    match r with
    | { y } when y == "" -> (y, 0)
    | { y } -> (y, 1)
  in
  let r = unique_use r in
  (r, y)
[%%expect.type {|
val match_anf_unique : record @ unique -> record * string
|}]

type tree =
  | Leaf
  | Node of { l : tree; x : int; r : tree }
[%%expect.type {|
type tree = Leaf | Node of { l : tree; x : int; r : tree; }
|}]

(* This output would be unsound with overwriting:
   If we naively replaced makeblock with reuseblock,
   then we would first overwrite r to have left child lr.
   But then, the overwrite of l still has to read the left child of r
   (as field_imm 0 *match*/329). But this value has been overwritten and so in fact,
   this code drops the rl and sets lr to be the inner child of both l and r.
*)
let swap_inner (t : tree) =
  match t with
  | Node ({ l = Node ({ r = lr } as l); r = Node ({ l = rl } as r) } as t) ->
    Node { t with l = Node { l with r = rl; }; r = Node { r with l = lr; }}
  | _ -> t
[%%expect.type {|
val swap_inner : tree -> tree
|}]

(* CR uniqueness: Update this test once overwriting is fully implemented.
   let swap_inner (t : tree) =
   match t with
   | Node { l = Node { r = lr } as l; r = Node { l = rl } as r } as t ->
   overwrite_ t with
   Node { l = overwrite_ l with Node { r = rl; };
   r = overwrite_ r with Node { l = lr; }}
   | _ -> t
   [%%expect{|

   |}]
*)

(***********************)
(* Barriers for guards *)

let match_guard r =
  match r with
  | { y } when String.equal y "" ->
    let r = aliased_use r in
    (r, y)
  | { y } ->
    let r = unique_use r in
    (r, y)
[%%expect.type {|
val match_guard : record @ unique -> record * string
|}]

let match_guard_unique (r @ unique) =
  match r with
  | { y } when String.equal ((unique_use r).x) "" -> y
  | _ -> ""
[%%expect.error {|
Line 3, characters 41-42:
3 |   | { y } when String.equal ((unique_use r).x) "" -> y
                                             ^
Error: This value is used here as unique, but it is also being read from at:
Line 3, characters 4-9:
3 |   | { y } when String.equal ((unique_use r).x) "" -> y
        ^^^^^

|}]

(********************************************)
(* Global allocations in overwritten fields *)

type option_record = { x : string option; y : string option }
[%%expect.type {|
type option_record = { x : string option; y : string option; }
|}]

let check_heap_alloc_in_overwrite (r : option_record @ unique) =
  overwrite_ r with { x = Some "" }
[%%expect.type {|
val check_heap_alloc_in_overwrite : option_record @ unique -> option_record
  @@ stateless
|}]

let check_heap_alloc_in_overwrite (r : option_record @ local unique) =
  overwrite_ r with { x = Some "" }
[%%expect.type {|
val check_heap_alloc_in_overwrite :
  option_record @ local unique -> option_record @ local
|}]

(*******************************)
(* Overwrite of mutable fields *)

type mutable_record = { mutable x : string; y : string }
[%%expect.type {|
type mutable_record = { mutable x : string; y : string; }
|}]

let update (r : mutable_record @ unique) =
  let x = overwrite_ r with { x = "foo" } in
  x.x
[%%expect.type {|
val update : mutable_record @ unique -> string @@ stateless
|}]

let update (r : mutable_record @ unique) =
  let x = overwrite_ r with { y = "foo" } in
  x.x
[%%expect.type {|
val update : mutable_record @ unique -> string
|}]

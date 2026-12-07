(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing -extension layout_poly_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let use_uncontended (x @ uncontended) = ()
let use_portable (x @ portable) = ()
let use_unique (x @ unique) = ()
let use_static (x @ static) = ()
let use_global (x @ global) = ()
[%%expect.type {|
val use_uncontended : 'a @ [< uncontended] -> unit @ 'm
val use_portable : 'a @ [< portable] -> unit @ 'm
val use_unique : 'a @ [< unique] -> unit @ 'm
val use_static : 'a @ [< static] -> unit @ 'm
val use_global : 'a @ [< global] -> unit @ 'm
|}]

(* FUNCTION APPLICATION *)

(* mode polymorphism is preserved across function applications *)
let id x = x
let id' x = id x
[%%expect.type {|
val id : 'a @ [< 'm] -> 'a @ [> 'm]
val id' : 'a @ [< 'm & global] -> 'a @ [> 'm | dynamic]
|}]

let foo (x @ portable) (y @ nonportable) =
  let x = id' x in
  let y = id' y in
  use_portable x;
  use_portable y
[%%expect.error {|
Line 5, characters 15-16:
5 |   use_portable y
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* [id'] imposes a global bound on its argument *)
let foo (x @ local) =
  let y = id' x in ()
[%%expect.error {|
Line 2, characters 14-15:
2 |   let y = id' x in ()
                  ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let y = id' x in ()
          ^
Warning 26 [unused-var]: unused variable "y".
|}]
[%%expect.type {|
|}]

(* HIGHER-ORDER FUNCTIONS *)

let foo (x @ portable) (y @ nonportable) =
  let x = (fun x -> x) x in
  let y = (fun y -> y) y in
  use_portable x;
  use_portable y
[%%expect.error {|
Line 5, characters 15-16:
5 |   use_portable y
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* higher-order application should propagate mode constraints *)
let apply f = fun x -> f x
[%%expect.type {|
val apply :
  ('a @ [> 'm] -> 'b @ [< 'n & global]) @ [< global] ->
  'a @ [< 'm] -> 'b @ [> 'n | dynamic]
|}]

let foo (x @ unique) (y @ aliased) =
  let x = apply id x in
  let y = apply id y in
  use_unique x;
  use_unique y
[%%expect.error {|
Line 5, characters 13-14:
5 |   use_unique y
                 ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let foo (x @ portable) (y @ nonportable) =
  let id x = x in
  let x = apply id x in
  let y = apply id y in
  use_portable x;
  use_portable y
[%%expect.error {|
Line 6, characters 15-16:
6 |   use_portable y
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* COMPOSITION *)

let compose f g x = f (g x)
[%%expect.type {|
val compose :
  ('a @ [> 'm | dynamic] -> 'b @ [< 'n & global]) @ [< global] ->
  ('c @ [> 'o] -> 'a @ [< 'm & global]) @ [< global] ->
  'c @ [< 'o] -> 'b @ [> 'n | dynamic]
|}]

(* mode polymorphism propagates through composition *)

let foo (x @ portable) (y @ nonportable) =
  let x = compose id id x in
  let y = compose id id y in
  use_portable x;
  use_portable y
[%%expect.error {|
Line 5, characters 15-16:
5 |   use_portable y
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* CHAINING APPLICATIONS *)

(* mode constraints propagate through a chain of polymorphic applications *)
let chain x =
  let y = id x in
  let z = id y in
  z
[%%expect.type {|
val chain : 'a @ [< 'm & global] -> 'a @ [> 'm | dynamic]
|}]

let foo (x @ unique) = use_unique (chain x)
[%%expect.type {|
val foo : 'a @ [< global unique] -> unit @ [> dynamic]
|}]

let foo (x @ portable) = use_portable (chain x)
[%%expect.type {|
val foo : 'a @ [< global portable] -> unit @ [> dynamic]
|}]

(* RECURSIVE FUNCTIONS *)

let rec recursive x n =
  if n <= 0 then x else recursive x (n - 1)
[%%expect.type {|
val recursive :
  'a @ [< 'm & global] ->
  int @ [< many uncontended read_write > dynamic] ->
  'a @ [< global > 'm | dynamic]
|}]

let foo (x @ portable) =
  let x = recursive x 10 in
  use_portable x
[%%expect.type {|
val foo : 'a @ [< global portable] -> unit @ [> dynamic]
|}]

let recursive' = recursive
[%%expect.type {|
val recursive' :
  'a @ [< 'm & global] ->
  int @ [< many uncontended read_write > dynamic] ->
  'a @ [< global > 'm | dynamic]
|}]

let foo (x @ nonportable) =
  let x = recursive x 10 in
  use_portable x
[%%expect.error {|
Line 3, characters 15-16:
3 |   use_portable x
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let rec map f = function
  | [] -> []
  | x :: xs -> f x :: map f xs
[%%expect.type {|
val map :
  ('a @ [> 'm | dynamic] -> 'b @ [< 'n & global]) @ [< global many] ->
  'a list @ [< 'm > dynamic] -> 'b list @ [< global > 'n | dynamic]
|}]

let foo (y @ portable) =
  let g () = y in
  let l = [(); (); ()] in
  let lg = map g l in
  use_portable lg
[%%expect.type {|
val foo : 'a @ [< global many portable] -> unit @ [> dynamic]
|}]

let foo (y @ nonportable) =
  let g () = y in
  let l = [(); (); ()] in
  let lg = map g l in
  use_portable lg
[%%expect.error {|
Line 5, characters 15-17:
5 |   use_portable lg
                   ^^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let foo (y @ portable) =
  let g () = y in
  let l = [(); (); ()] in
  let lg = map g l in
  use_portable lg
[%%expect.type {|
val foo : 'a @ [< global many portable] -> unit @ [> dynamic]
|}]

let foo (y @ nonportable) =
  let g () = y in
  let l = [(); (); ()] in
  let lg = map g l in
  use_portable lg
[%%expect.error {|
Line 5, characters 15-17:
5 |   use_portable lg
                   ^^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* SEQUENCING *)

(* using a value and returning it *)
let use_and_return x = ignore x; x
[%%expect.type {|
val use_and_return :
  'a @ [< 'm & global many uncontended forkable unyielding read_write] ->
  'a @ [> 'm | aliased]
|}]

(* contended values cannot be use_and_returned due to uncontended bound *)
let foo (x @ contended) = use_and_return x
[%%expect.error {|
Line 1, characters 41-42:
1 | let foo (x @ contended) = use_and_return x
                                             ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

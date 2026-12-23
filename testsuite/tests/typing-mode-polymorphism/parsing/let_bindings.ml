(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 expect;
*)

(*
 * This file tests parsing of polymorphic mode variables and bounds in
 * annotations on let bindings and expressions
*)

(* CR-soon mode-polymorphism: The following examples have bad principal types.
   When looking at their underlying graphs, this is due to an ill-leveled mode graph.
   Under [-principal], the mode variables of a let-bound annotation are shared between
   later uses in the same structure, so uses that need different modes are rejected.

   Printing then zaps the shared variables.

   The ill-leveled graph is due to to a bug in the typing of let: In principal mode, the
   typing of let stores a type which has a generalized structure into the environment
   The type is then instantiated, inference continues, and finally the copy is fully
   generalized. However, this does not yield the same modes as generalizing the original
   type in the environment, and leads to an ill-leveled exposed mode graph. *)

let stash : string ref option ref = ref None
module X = struct
  let f : string ref @ [< 'm] -> string ref @ [> 'm] = fun x -> x
  let at_global () = stash := Some (f (ref "y"))
  let at_local () = let s @ local = ref "x" in let _ = f s in ()
end
[%%expect{|
val stash : string ref option ref = {contents = None}
module X :
  sig
    val f :
      string ref @ [< 'm & 'n] ->
      string ref @ [> 'm | 'n mod many portable forkable unyielding stateless]
    val at_global : unit @ 'm -> unit @ [> dynamic]
    val at_local : unit @ 'm -> unit @ 'n
  end
|}, Principal{|
val stash : string ref option ref = {contents = None}
Line 5, characters 57-58:
5 |   let at_local () = let s @ local = ref "x" in let _ = f s in ()
                                                             ^
Error: This value is "local" but is expected to be "global".
|}]

let f : 'a @ [< 'm] -> 'a @ [> 'm] = fun x -> x
[%%expect{|
val f : 'a @ [< 'm] -> 'a @ [> 'm] = <fun>
|}, Principal{|
val f :
  'a @ [< global many portable uncontended forkable unyielding stateless read_write] ->
  'a @ [> aliased nonportable contended stateful immutable dynamic] = <fun>
|}]

let i = (fun x -> x : 'a @ [< 'm] -> 'a @ [> 'm])
[%%expect{|
val i : 'a @ [< 'm] -> 'a @ [> 'm] = <fun>
|}, Principal{|
val i :
  'a @ [< global many portable uncontended forkable unyielding stateless read_write] ->
  'a @ [> aliased nonportable contended stateful immutable dynamic] = <fun>
|}]

(* Constant bounds are allowed in let binding annotations *)

let j : 'a @ [< 'm & portable] -> 'a @ [> 'm] = fun x -> x
[%%expect{|
val j : 'a @ [< 'm & portable] -> 'a @ [> 'm] = <fun>
|}, Principal{|
val j :
  'a @ [< global many portable uncontended forkable unyielding stateless read_write] ->
  'a @ [> aliased nonportable contended stateful immutable dynamic] = <fun>
|}]

(* Combined bounds are allowed in let binding annotations *)

let k : 'a @ [< 'n > 'm] -> 'a @ [< 'm > 'n] = fun x -> x
[%%expect{|
val k : 'a @ [< 'm > 'n] -> 'a @ [< 'n > 'm] = <fun>
|}, Principal{|
val k :
  'a @ [< global many uncontended forkable unyielding read_write > aliased nonportable stateful dynamic] ->
  'a @ [< global many uncontended forkable unyielding read_write > aliased nonportable stateful dynamic] =
  <fun>
|}]

(* Mode variables in recursive let bindings *)

(* CR-soon mode-polymorphism: the printing of [f] below is wrong, even without
   [-principal]. This is due to the same bug outlined above: recursive let bindings
   also leak a generalized scheme earlier than it should, and yields an ill-leveled
   mode graph *)

let rec f : 'a @ [< 'm] -> 'a @ [> 'm] = fun x -> x
[%%expect{|
val f :
  'a @ [< global many unique portable uncontended forkable unyielding stateless read_write static] ->
  'a @ 'm = <fun>
|}, Principal{|
val f :
  'a @ [< global many portable uncontended forkable unyielding stateless read_write] ->
  'a @ [> aliased nonportable contended stateful immutable dynamic] = <fun>
|}]

let rec i = (fun x -> x : 'a @ [< 'm] -> 'a @ [> 'm])
[%%expect{|
val i : 'a @ [< 'm] -> 'a @ [> 'm] = <fun>
|}, Principal{|
val i :
  'a @ [< global many portable uncontended forkable unyielding stateless read_write] ->
  'a @ [> aliased nonportable contended stateful immutable dynamic] = <fun>
|}]

(* Note that the the type of [f] (without [-principal] does not correspond to the printed
   type) *)
let use_portable (x @ portable) = ()
let foo (x @ portable) =
  let y = f x in
  use_portable y
[%%expect{|
val use_portable : 'a @ [< portable] -> unit @ 'm = <fun>
val foo :
  'a @ [< global many unique portable uncontended forkable unyielding stateless read_write static] ->
  unit @ [> dynamic] = <fun>
|}, Principal{|
val use_portable : 'a @ [< portable] -> unit @ 'm = <fun>
Line 4, characters 15-16:
4 |   use_portable y
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(* However, the final graph is still ill-leveled, which can cause issues such as the
  following, where typing [c] before [a] is rejected, but typing [a] before [c] (in non
  principal mode) is accepted. *)
module _ = struct
  let rec f : 'a @ [< 'm] -> 'a @ [> 'm] = fun x -> x
  let c (x @ portable) : _ @ portable = f x
  let a (x @ nonportable) = f x
end
[%%expect{|
Line 4, characters 30-31:
4 |   let a (x @ nonportable) = f x
                                  ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

module _ = struct
  let rec f : 'a @ [< 'm] -> 'a @ [> 'm] = fun x -> x
  let a (x @ nonportable) = f x
  let c (x @ portable) : _ @ portable = f x
end
[%%expect{|
|}, Principal{|
Line 4, characters 40-43:
4 |   let c (x @ portable) : _ @ portable = f x
                                            ^^^
Error: This value is "nonportable" but is expected to be "portable".
|}]

let rec h : ('a. 'a -> 'a -> 'a) @ [< 'm] -> int @ [> 'm] = fun k -> k 1 2
[%%expect{|
val h :
  ('a. 'a -> ('a -> 'a) @ [> local nonportable stateful]) @ [< global many unique portable uncontended forkable unyielding stateless read_write] ->
  int @ [> dynamic] = <fun>
|}, Principal{|
val h :
  ('a. 'a -> ('a -> 'a) @ [> local nonportable stateful]) @ [< global many portable uncontended forkable unyielding stateless read_write] ->
  int @ [> aliased nonportable contended stateful immutable dynamic] = <fun>
|}]

let rec h = (fun k -> k 1 2 : ('a. 'a -> 'a -> 'a) @ [< 'm & global] -> int @ [> 'm])
[%%expect{|
val h : ('a. 'a -> 'a -> 'a) @ [< 'm & global] -> int @ [> 'm | dynamic] =
  <fun>
|}, Principal{|
val h :
  ('a. 'a -> 'a -> 'a) @ [< global many portable uncontended forkable unyielding stateless read_write] ->
  int @ [> aliased nonportable contended stateful immutable dynamic] = <fun>
|}]

let rec g () = f (fun x -> x)
and f = (fun k -> ignore (k ""); k 1 : ('a. 'a -> 'a) @ [< 'm] -> int)
[%%expect{|
val g : unit @ 'm -> int @ [> dynamic] = <fun>
val f :
  ('a. 'a -> 'a) @ [< many] ->
  int @ [< global many uncontended forkable unyielding read_write > aliased nonportable stateful dynamic] =
  <fun>
|}, Principal{|
val g : unit @ 'm -> int @ [> dynamic] = <fun>
val f : ('a. 'a -> 'a) @ [< many] -> int = <fun>
|}]

let rec g () = let r = stack_ (ref 1) in f r; ()
and f = (fun _ -> () : int ref @ [< global] -> unit)
[%%expect{|
Line 1, characters 43-44:
1 | let rec g () = let r = stack_ (ref 1) in f r; ()
                                               ^
Error: This value is "local" but is expected to be "global".
|}]

(* Invalid: mode variables are only allowed on function types *)

let (x @ 'm) = fun y -> y
[%%expect{|
Line 1, characters 9-11:
1 | let (x @ 'm) = fun y -> y
             ^^
Error: Mode variables and mode bounds are only allowed on function types.
|}]

let x : int @ [< 'm] = 5
[%%expect{|
Line 1, characters 14-20:
1 | let x : int @ [< 'm] = 5
                  ^^^^^^
Error: Mode variables and mode bounds are only allowed on function types.
|}]

(* Mode variables are scoped like type variables *)

let f (_ : unit -> 'a @ 'm) : unit -> 'a @ 'm = fun () -> ""
[%%expect{|
val f : (unit -> string @ [< 'm > 'n]) @ 'o -> unit -> string @ [< 'n > 'm] =
  <fun>
|}]

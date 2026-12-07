(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let id x = x
[%%expect.type {|
|}]

let foo x = 42
[%%expect.type {|
|}]

let foo x = id x
[%%expect.type {|
|}]

let foo f x = f x
[%%expect.type {|
|}]

let foo =
  let id x = x in
  fun x -> id x
[%%expect.type {|
|}]

let foo a b = a + b
[%%expect.type {|
|}]


(* records *)

type ('a,'b) mytypemod = { x : 'a; y : 'b @@ portable }

let foo t = t.x
[%%expect.type {|
|}]

let foo t = t.y
[%%expect.type {|
|}]

let foo x z = x.y
[%%expect.type {|
|}]


let x =
  let foo x = x in
  let _ @ contended = foo (ref 42 : _ @ contended ) in
  let _ @ uncontended = foo  (ref 41 : _ @ uncontended) in
  foo
[%%expect.error {|
Line 1, characters 4-5:
1 | let x =
        ^
Error: The type of this expression,
       "'_weak1 -> '_weak1 @ [> aliased nonportable stateful dynamic]",
       contains the non-generalizable type variable(s): "'_weak1".
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}]

type ('a,'b) mytype = { x : 'a; y : 'b }
[%%expect.type {|
|}]

let foo x y = { x; y }
[%%expect.type {|
|}]

let foo x = fun y -> { x; y }
[%%expect.type {|
|}]

let foo x = { x; y = 42 }
[%%expect.type {|
|}]

let foo r = { r with y = 42 }
[%%expect.type {|
|}]

type 'a myref = { mutable x : 'a }
[%%expect.type {|
|}]

let create a = { x = a }
[%%expect.type {|
|}]

let read r = r.x
[%%expect.type {|
|}]

let store r = fun a -> r.x <- a
[%%expect.type {|
|}]

(* products *)

let dupl x = (x, x)
[%%expect.type {|
|}]

let prod x y = (x, y)
[%%expect.type {|
|}]

let prod_eta x = fun y -> (x, y)
[%%expect.type {|
|}]

let fst (a, _) = a
let snd (_, b) = b
[%%expect.type {|
|}]

let foo x = fun y ->
  let x' = fst (x,y) in
  let y' = snd (x,y) in
  (x', y')
[%%expect.type {|
|}]

(* currying *)

let foo x y = x
[%%expect.type {|
|}]

let foo x y = y
[%%expect.type {|
|}]

let id x = x
let foo x y = id x
[%%expect.type {|
|}]

let foo f = fun x -> fun y -> f x y
[%%expect.type {|
|}]

let fst x = fun y -> x
[%%expect.type {|
|}]
let snd x = fun y -> y
[%%expect.type {|
|}]

let foo x y = ref x
[%%expect.type {|
|}]

let foo (x @ aliased) y = ref x
[%%expect.type {|
|}]

let foo (x @ contended) y = x
[%%expect.type {|
|}]

let foo x y z = 42
[%%expect.type {|
|}]

let foo x y = (x, y)
[%%expect.type {|
|}]

let foo x y z = (y,z)
[%%expect.type {|
|}]

(* annotations *)

let legacy_id : 'a -> 'a = fun x -> x
[%%expect.type {|
|}]

let foo (x @ local) = x
[%%expect.type {|
|}]

let foo x = exclave_ x
[%%expect.type {|
|}]

let foo (x @ portable) = x
[%%expect.type {|
|}]

let foo : (unit -> unit) @ portable = fun () -> ()
[%%expect.type {|
|}]

let foo (y @ unique) (z @ portable) = z
[%%expect.type {|
|}]

let foo (x @ local) (y @ unique) (z @ portable) = exclave_ (x, y, z)
[%%expect.type {|
|}]

(* middle mode annotations *)

let foo (x @ read) = ()
[%%expect.type {|
|}]

let foo x : _ @ read = x
[%%expect.type {|
|}]

(* if a type is annotated, mode crossing has an effect on the bounds of mode variable *)

type intref = { mutable v : int }

let foo (x : intref) (f : intref @ local -> int) = f x
[%%expect.type {|
|}]

let foo (f : int -> int) x y = f
[%%expect.type {|
|}]

let foo (f : intref @ local -> int) (x : intref) (y : intref) = f x
[%%expect.type {|
|}]

(* aliases of non-polymorphic functions *)

let map = List.map
[%%expect.type {|
|}]

let map f l = List.map f l
[%%expect.type {|
|}]

let map_eta f = fun l -> List.map f l
[%%expect.type {|
|}]

(* modules *)

 module Counter : sig
  type t

  val incr : t -> t

  val to_int : t -> int
end = struct
  type t = int

  let incr n = n + 1

  let to_int = fun n -> n
 end
 [%%expect.type {|
|}]

let incr n = Counter.incr n
[%%expect.type {|
|}]

let incr = Counter.incr
[%%expect.type {|
|}]

let incr n = n + 1
[%%expect.type {|
|}]

let id x = x
[%%expect.type {|
|}]

module Foo : sig
  type t

  val id_portable : t @ portable -> t @ portable

  val id_nonportable : t -> t

  val bar : t @ portable -> t
end = struct
  type t = unit -> unit

  let id_portable = id

  let id_nonportable = id

  let bar = id
end
[%%expect.type {|
|}]

module Foo : sig
  type t

  val illegal : t -> t @ portable
end = struct
  type t = unit -> unit

  let illegal = id
end
[%%expect.error {|
Lines 5-9, characters 6-3:
5 | ......struct
6 |   type t = unit -> unit
7 |
8 |   let illegal = id
9 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = unit -> unit
           val illegal : 'a @ [< 'm] -> 'a @ [> 'm]
         end
       is not included in
         sig type t val illegal : t -> t @ portable end
       Values do not match:
         val illegal : 'a @ [< 'm] -> 'a @ [> 'm]
       is not included in
         val illegal : t -> t @ portable
       The type
         "t @ [< 'm > nonportable stateful dynamic] ->
         t @ [> 'm | nonportable stateful dynamic]"
       is not compatible with the type "t -> t @ portable"
       The return mode was expected to be "portable" but is "nonportable"
|}]
[%%expect.type {|
|}]

(* variant types *)

type 'a option' = None' | Some' of 'a

let wrap x = Some' x
[%%expect.type {|
|}]

let unwrap_or default = function
  | None' -> default
  | Some' x -> x
[%%expect.type {|
|}]

type ('a, 'b) either = Left of 'a | Right of 'b

let map_left f = function
  | Left x -> Left (f x)
  | Right y -> Right y
[%%expect.type {|
|}]

(* recursive functions *)

let rec length = function
  | [] -> 0
  | _ :: tl -> 1 + length tl
[%%expect.type {|
|}]

let rec map f = function
  | [] -> []
  | x :: xs -> f x :: map f xs
[%%expect.type {|
|}]

(* if/then/else *)

let choose b x y = if b then x else y
[%%expect.type {|
|}]

(* nested closures *)

let nest x = fun () -> fun () -> fun () -> x
[%%expect.type {|
|}]

(* sequencing: using x then returning it *)

let use_and_return x = ignore x; x
[%%expect.type {|
|}]

(* multiple distinct mode variables *)

let swap (a, b) = (b, a)
[%%expect.type {|
|}]

let both_id x y = (x, y)
[%%expect.type {|
|}]

(* let bindings preserving modes *)

let let_chain x =
  let a = x in
  let b = a in
  let c = b in
  c
[%%expect.type {|
|}]

(* mode polymorphism with option type *)

let map_option f = function
  | None -> None
  | Some x -> Some (f x)
[%%expect.type {|
|}]

(* Currying over three arguments *)

let triple x y z = (x, y, z)
[%%expect.type {|
|}]

let flip f (x, y) = f (y, x)
[%%expect.type {|
|}]

let flip f x y = f y x
[%%expect.type {|
|}]


let flip f = fun x -> fun y -> f y x
[%%expect.type {|
|}]

let stateful x : _ @ stateful = x
let stateful_nonportable x : _ @ stateful nonportable = x
[%%expect.type {|
|}]

let opaque_return x y = Sys.opaque_identity x
let global_opaque_return x : _ @ global = fun y -> Sys.opaque_identity x
[%%expect.type {|
|}]

let _ : (string -> (unit -> string) @ local) ref = ref opaque_return
[%%expect.type {|
|}]

let _ : (string -> (unit -> string) @ local) ref = ref global_opaque_return
[%%expect.type {|
|}]

type 'a cell = { mutable v : 'a }

let store_and_read c x () =
  c.v <- x;
  let _ = c.v in
  ()
[%%expect.type {|
|}]

let _ :
    (string cell @ once ->
     (string -> (unit -> unit) @ once) @ once) ref =
  ref store_and_read
[%%expect.type {|
|}]

(* With [-principal], the underlying constraint prevents a [many] final closure
   when [c] is [once]. The surrounding [ref] prevents subsumption. *)
let _ :
    (string cell @ once ->
     (string -> (unit -> unit) @ many) @ once) ref =
  ref store_and_read
[%%expect.type {|
|}]

let k a b = a
let foo x = (k x).contents
[%%expect.error {|
Line 1, characters 12-17:
1 | let foo x = (k x).contents
                ^^^^^
Error: This expression has type "'a -> 'b" which is not a record type.
|}]
[%%expect.type {|
|}]

let optional_arg ?(g = fun x y -> x) () = ()
[%%expect.type {|
|}]

let shared_curry g = [g; (fun x y -> y)]
[%%expect.type {|
|}]

let labelled_curry ~g () = ignore (g == (fun x y -> x))
[%%expect.type {|
|}]

let optional_curry ?g () = ignore (g == Some (fun x y -> x))
[%%expect.type {|
|}]


let curry_edge_to_printed_curry f a b c =
  ignore (f == fun _ (_ : int ref) _ -> ()); f a b c
[%%expect.type {|
|}]

let curry_acc_mismatch_crash f k a =
  ignore (f == (fun x y z -> z));
  let h = f a in
  k (fun () -> let _ = h in ());
  ()
[%%expect.type {|
|}]

let curry_acc_mismatch_imprecise f k a =
  ignore (f == (fun x (y @ local) z -> z));
  let h = f a in
  k (fun () -> let _ = h in ()); ()
[%%expect.type {|
|}]

let empty_heads (x @ local once unforkable yielding)
    (f : a:int -> b:int -> _ @ local once -> _) g =
  exclave_ (if true then f x else fun ~a:_ -> g)
[%%expect.type {|
|}]

module Curry_inclusion : sig val g : ('a -> int) -> unit end = struct
  let g f = ignore (f == (fun (x @ local) y z -> z))
end
[%%expect.error {|
Lines 1-3, characters 63-3:
1 | ...............................................................struct
2 |   let g f = ignore (f == (fun (x @ local) y z -> z))
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val g :
             ('a @ [> local] -> 'b @ 'm -> 'c @ [< 'n] -> 'c @ [> 'n]) @ [< many uncontended read_write] ->
             unit @ [> dynamic]
         end
       is not included in
         sig val g : ('a -> int) -> unit end
       Values do not match:
         val g :
           ('a @ [> local] -> 'b @ 'm -> 'c @ [< 'n] -> 'c @ [> 'n]) @ [< many uncontended read_write] ->
           unit @ [> dynamic]
       is not included in
         val g : ('a -> int) -> unit
       The type
         "('a @ [> local] -> 'b @ 'm -> 'c @ [< 'n] -> 'c @ [> 'n]) @ [< many uncontended read_write] ->
         unit @ [> dynamic]"
       is not compatible with the type "('a -> int) -> unit"
       Type "'b @ 'm -> 'c @ [< 'n] -> 'c @ [> 'n]" is not compatible with type
         "int"
|}]
[%%expect.type {|
|}]

let call_and_return f x = f x, f
[%%expect.type {|
|}]

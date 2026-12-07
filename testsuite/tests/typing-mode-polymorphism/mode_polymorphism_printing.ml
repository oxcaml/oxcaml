(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let id x = x

let foo x = 42

let foo x = id x

let foo f x = f x

let foo =
  let id x = x in
  fun x -> id x

let foo a b = a + b


(* records *)

type ('a,'b) mytypemod = { x : 'a; y : 'b @@ portable }

let foo t = t.x

let foo t = t.y

let foo x z = x.y


let x =
  let foo x = x in
  let _ @ contended = foo (ref 42 : _ @ contended ) in
  let _ @ uncontended = foo  (ref 41 : _ @ uncontended) in
  foo
[%%expect.error {|
Line 29, characters 4-5:
29 | let x =
         ^
Error: The type of this expression,
       "'_weak1 -> '_weak1 @ [> aliased nonportable stateful dynamic]",
       contains the non-generalizable type variable(s): "'_weak1".
       (see manual section 6.1.2)
|}]

type ('a,'b) mytype = { x : 'a; y : 'b }

let foo x y = { x; y }

let foo x = fun y -> { x; y }

let foo x = { x; y = 42 }

let foo r = { r with y = 42 }

type 'a myref = { mutable x : 'a }

let create a = { x = a }

let read r = r.x

let store r = fun a -> r.x <- a

(* products *)

let dupl x = (x, x)

let prod x y = (x, y)

let prod_eta x = fun y -> (x, y)

let fst (a, _) = a
let snd (_, b) = b

let foo x = fun y ->
  let x' = fst (x,y) in
  let y' = snd (x,y) in
  (x', y')

(* currying *)

let foo x y = x

let foo x y = y

let id x = x
let foo x y = id x

let foo f = fun x -> fun y -> f x y

let fst x = fun y -> x
let snd x = fun y -> y

let foo x y = ref x

let foo (x @ aliased) y = ref x

let foo (x @ contended) y = x

let foo x y z = 42

let foo x y = (x, y)

let foo x y z = (y,z)

(* annotations *)

let legacy_id : 'a -> 'a = fun x -> x

let foo (x @ local) = x

let foo x = exclave_ x

let foo (x @ portable) = x

let foo : (unit -> unit) @ portable = fun () -> ()

let foo (y @ unique) (z @ portable) = z

let foo (x @ local) (y @ unique) (z @ portable) = exclave_ (x, y, z)

(* middle mode annotations *)

let foo (x @ read) = ()

let foo x : _ @ read = x

(* if a type is annotated, mode crossing has an effect on the bounds of mode variable *)

type intref = { mutable v : int }

let foo (x : intref) (f : intref @ local -> int) = f x

let foo (f : int -> int) x y = f

let foo (f : intref @ local -> int) (x : intref) (y : intref) = f x

(* aliases of non-polymorphic functions *)

let map = List.map

let map f l = List.map f l

let map_eta f = fun l -> List.map f l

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

let incr n = Counter.incr n

let incr = Counter.incr

let incr n = n + 1

let id x = x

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

module Foo : sig
  type t

  val illegal : t -> t @ portable
end = struct
  type t = unit -> unit

  let illegal = id
end
[%%expect.error {|
Lines 147-151, characters 6-3:
147 | ......struct
148 |   type t = unit -> unit
149 |
150 |   let illegal = id
151 | end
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

(* variant types *)

type 'a option' = None' | Some' of 'a

let wrap x = Some' x

let unwrap_or default = function
  | None' -> default
  | Some' x -> x

type ('a, 'b) either = Left of 'a | Right of 'b

let map_left f = function
  | Left x -> Left (f x)
  | Right y -> Right y

(* recursive functions *)

let rec length = function
  | [] -> 0
  | _ :: tl -> 1 + length tl

let rec map f = function
  | [] -> []
  | x :: xs -> f x :: map f xs

(* if/then/else *)

let choose b x y = if b then x else y

(* nested closures *)

let nest x = fun () -> fun () -> fun () -> x

(* sequencing: using x then returning it *)

let use_and_return x = ignore x; x

(* multiple distinct mode variables *)

let swap (a, b) = (b, a)

let both_id x y = (x, y)

(* let bindings preserving modes *)

let let_chain x =
  let a = x in
  let b = a in
  let c = b in
  c

(* mode polymorphism with option type *)

let map_option f = function
  | None -> None
  | Some x -> Some (f x)

(* Currying over three arguments *)

let triple x y z = (x, y, z)

let flip f (x, y) = f (y, x)

let flip f x y = f y x


let flip f = fun x -> fun y -> f y x

let stateful x : _ @ stateful = x
let stateful_nonportable x : _ @ stateful nonportable = x

let opaque_return x y = Sys.opaque_identity x
let global_opaque_return x : _ @ global = fun y -> Sys.opaque_identity x

let _ : (string -> (unit -> string) @ local) ref = ref opaque_return

let _ : (string -> (unit -> string) @ local) ref = ref global_opaque_return

type 'a cell = { mutable v : 'a }

let store_and_read c x () =
  c.v <- x;
  let _ = c.v in
  ()

let _ :
    (string cell @ once ->
     (string -> (unit -> unit) @ once) @ once) ref =
  ref store_and_read

(* With [-principal], the underlying constraint prevents a [many] final closure
   when [c] is [once]. The surrounding [ref] prevents subsumption. *)
let _ :
    (string cell @ once ->
     (string -> (unit -> unit) @ many) @ once) ref =
  ref store_and_read

let k a b = a
let foo x = (k x).contents
[%%expect.error {|
Line 98, characters 12-17:
98 | let foo x = (k x).contents
                 ^^^^^
Error: This expression has type "'a -> 'b" which is not a record type.
|}]

let optional_arg ?(g = fun x y -> x) () = ()

let shared_curry g = [g; (fun x y -> y)]

let labelled_curry ~g () = ignore (g == (fun x y -> x))

let optional_curry ?g () = ignore (g == Some (fun x y -> x))


let curry_edge_to_printed_curry f a b c =
  ignore (f == fun _ (_ : int ref) _ -> ()); f a b c

let curry_acc_mismatch_crash f k a =
  ignore (f == (fun x y z -> z));
  let h = f a in
  k (fun () -> let _ = h in ());
  ()

let curry_acc_mismatch_imprecise f k a =
  ignore (f == (fun x (y @ local) z -> z));
  let h = f a in
  k (fun () -> let _ = h in ()); ()

let empty_heads (x @ local once unforkable yielding)
    (f : a:int -> b:int -> _ @ local once -> _) g =
  exclave_ (if true then f x else fun ~a:_ -> g)

module Curry_inclusion : sig val g : ('a -> int) -> unit end = struct
  let g f = ignore (f == (fun (x @ local) y z -> z))
end
[%%expect.error {|
Lines 28-30, characters 63-3:
28 | ...............................................................struct
29 |   let g f = ignore (f == (fun (x @ local) y z -> z))
30 | end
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

let call_and_return f x = f x, f

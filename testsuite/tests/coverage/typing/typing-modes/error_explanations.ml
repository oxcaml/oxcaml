(* TEST
    flags = "-keywords 5.3 -extension layout_poly_alpha \
             -extension runtime_metaprogramming -legacy-mode-syntax";
    oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modes/error_explanations.ml, an expect test. *)

(* The explanations that mode errors give for why a value has a mode, or is
   expected to have one: one case per kind of explanation that other tests
   don't show. *)

(* Letops *)
let ( let* ) x f = f x
[%%expect.type {|
val ( let* ) : 'a -> ('a -> 'b) -> 'b
|}]

let f (local_ x : int ref) = let* _ = 1 in x
[%%expect.error {|
File "_", line 1, characters 43-44:
Error: The value x is local to the parent region
       but is expected to be global
         because it is used in a letop (at file "<phrase_1>", line 1, characters 29-44).
|}]


(* Reading the elements of an array *)
let f (a : int ref array @ contended) =
  match a with [| x |] -> x | _ -> assert false
[%%expect.error {|
File "_", line 1, characters 15-22:
Error: This value is contended
       but is expected to be shared or uncontended
         because its array elements is being read.
|}]
(* CR-someday lwhite: "its array elements is being read" should be "its array
   elements are being read". *)


let f (a : int ref array @ immutable) =
  match a with [| x |] -> x | _ -> assert false
[%%expect.error {|
File "_", line 1, characters 15-22:
Error: This value is immutable
       but is expected to be read or read_write
         because its array elements is being read.
|}]


(* Arrays containing values *)
let f () =
  let x @ local = ref 1 in
  let a = [| x |] in
  a
[%%expect.warn {|
File "_", line 2, characters 6-7:
Warning 26 [unused-var]: unused variable a.
|}]
[%%expect.error {|
File "_", line 2, characters 13-14:
Error: This value is local
       but is expected to be global
         because it is an element (with some modality) of the array at file "<phrase_4>", line 2, characters 10-17.
|}]


(* Top-level expressions *)
;;
stack_ (ref 1)
[%%expect.error {|
File "_", line 1, characters 0-14:
Error: This value is local
       but is expected to be global because it is a top-level expression.
|}]


let x = stack_ (1, 2)
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: The expression is local because it is stack_-allocated.
       However, the expression highlighted is expected to be global
         because it is the value x in the structure at file "<phrase_6>", line 1, characters 0-21
         which is expected to be global
         because modules always need to be allocated on the heap.
|}]


(* Forcing lazy values *)
let f (x : int Lazy.t @ contended) = match x with lazy y -> y
[%%expect.error {|
File "_", line 1, characters 50-56:
Error: This value is contended
       but is expected to be uncontended
         because it is a lazy value being forced.
|}]


let f (local_ y : int ref) = lazy (ignore y)
[%%expect.error {|
File "_", line 1, characters 42-43:
Error: The value y is local to the parent region
       but is expected to be global
         because it is used inside the lazy expression at file "<phrase_8>", line 1, characters 29-44
         which is expected to be global
         because lazy expressions always need to be allocated on the heap.
|}]


(* Optional argument wrappers *)
let f ?(x : int ref option) () = x
[%%expect.type {|
val f : ?x:int ref -> (unit -> int ref option) @ local
|}]
let g (local_ y) = f ~x:y ()
[%%expect.error {|
File "_", line 1, characters 24-25:
Error: This value is local to the parent region
       but is expected to be global
         because it is to be put in an optional argument wrapper (and thus an allocation)
         which is expected to be local to the parent region or global
         because it is an argument in a tail call.
|}]


let f ?x () = x
[%%expect.type {|
val f : ('a : any). ?x:'a -> (unit -> 'a option) @ local
|}]
let g (local_ y : int ref) = f ?x:(Some y) ()
[%%expect.error {|
File "_", line 1, characters 40-41:
Error: This value is local to the parent region
       but is expected to be global
         because it is contained (via constructor Some) in the value at file "<phrase_12>", line 1, characters 34-42
         which is expected to be global because it is an allocation
         which is expected to be local to the parent region or global
         because it is an argument in a tail call.
|}]


let g (local_ y : int ref) = let f ?x () = x in f ~x:y ()
[%%expect.error {|
File "_", line 1, characters 53-54:
Error: This value is local to the parent region
       but is expected to be global
         because it is to be put in an optional argument wrapper (and thus an allocation)
         which is expected to be local to the parent region or global
         because it is an argument in a tail call.
|}]


(* Partial applications omitting optional parameters *)
let g (local_ h : ?x:int -> unit -> int) : unit -> int = h
[%%expect.error {|
File "_", line 1, characters 57-58:
Error: This value is local to the parent region
       but is expected to be global
         because it is to omit some parameters by partial application (and thus an allocation)
         which is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]


(* Partial applications *)
let f (local_ x : int ref) (y : int) = y
[%%expect.type {|
val f : int ref @ local -> int -> int
|}]
let g (local_ x : int ref) = f x
[%%expect.error {|
File "_", line 1, characters 29-32:
Error: This value is local
       but is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
Hint: This is a partial application
      Adding 1 more argument may make the value non-local
|}]


(* Tuples *)
let f (local_ x : int ref) = let t = (x, 1) in (t : _ @ global)
[%%expect.error {|
File "_", line 1, characters 48-49:
Error: This value is local
         because it is allocated at file "<phrase_17>", line 1, characters 37-43 containing data
         which is local to the parent region
         because it is a tuple that contains the expression at file "<phrase_17>", line 1, characters 38-39
         which is local to the parent region.
       However, the highlighted expression is expected to be global.
|}]


let f (local_ x : int ref) : int ref * int = (x, 1)
[%%expect.error {|
File "_", line 1, characters 46-47:
Error: This value is local to the parent region
       but is expected to be global
         because it is an element of the tuple at file "<phrase_18>", line 1, characters 45-51
         which is expected to be global because it is an allocation
         which is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]


(* Objects and classes *)
let f (local_ x : int ref) = object method m = x end
[%%expect.error {|
File "_", line 1, characters 47-48:
Error: The value x is local to the parent region
       but is expected to be global
         because it is used in an object (at file "<phrase_19>", line 1, characters 29-52).
|}]


class c = object method m = () end
[%%expect.type {|
class c : object method m : unit end
|}]
let f (x : c @ portable) = x
[%%expect.type {|
val f : c @ portable -> c
|}]
let g = f (new c)
[%%expect.error {|
File "_", line 1, characters 10-17:
Error: This value is nonportable but is expected to be portable.
|}]


(* Closures *)
let f (x : int ref @ shared) (y : int ref @ corrupted) =
  let (g @ portable) () = ignore !x; y := 1 in g
[%%expect.warn {|
File "_", line 1, characters 7-8:
Warning 26 [unused-var]: unused variable g.
|}]
[%%expect.error {|
File "_", line 1, characters 34-35:
Error: This value is contended
         because it is used inside the function at file "<phrase_23>", line 1, characters 21-43
         which is expected to be portable.
       However, the highlighted expression is expected to be uncontended.
|}]


let f (x : int ref @ shared) (y : int ref @ corrupted) =
  let (g @ shareable) () = ignore !x; y := 1 in g
[%%expect.warn {|
File "_", line 1, characters 7-8:
Warning 26 [unused-var]: unused variable g.
|}]
[%%expect.error {|
File "_", line 1, characters 35-36:
Error: This value is shared but is expected to be uncontended.
|}]


let f (local_ x : int ref) (y : int ref) =
  let g () = ignore x; ignore y in (g : _ @ global)
[%%expect.warn {|
File "_", line 1, characters 6-7:
Warning 26 [unused-var]: unused variable g.
|}]
[%%expect.error {|
File "_", line 1, characters 20-21:
Error: This value is local to the parent region but is expected to be global.
|}]


(* Effect handlers: the cases of a [match] or [try] with effect cases are run
   by a handler closure, so what they use must be global. *)
let f (x @ local) g =
  match g () with
  | () -> ignore x
  | effect _, k -> Effect.Deep.continue k ()
[%%expect.error {|
File "_", line 2, characters 17-18:
Error: The value x is local to the parent region
       but is expected to be global
         because it is used in a pattern match with effect cases (at file "<phrase_26>", lines 1-3, characters 2-44).
|}]


let f (x @ local) g =
  try g () with
  | effect _, k -> ignore x; Effect.Deep.continue k ()
[%%expect.error {|
File "_", line 2, characters 26-27:
Error: The value x is local to the parent region
       but is expected to be global
         because it is used in a try-with with effect cases (at file "<phrase_27>", lines 1-2, characters 2-54).
|}]


(* Instantiating a layout-polymorphic value needs it to be static. *)
module F (M : sig val poly_ id : 'a -> 'a end) = struct
  let x = M.id 1
end
[%%expect.error {|
File "_", line 1, characters 10-14:
Error: The value M.id is dynamic
       but is expected to be static
         because it is layout-polymorphic and being instantiated here.
|}]


(* Joins of incomparable modes: the error is explained by one of them *)
let f (a : int ref @ read) (b : int ref @ write) c =
  let x = if c then a else b in (x : _ @ read_write)
[%%expect.error {|
File "_", line 1, characters 33-34:
Error: This value is weaker than read but is expected to be read_write.
|}]


let f (a : int ref @ read) (b : int ref @ write) c =
  let x = if c then a else b in (x : _ @ read)
[%%expect.error {|
File "_", line 1, characters 33-34:
Error: This value is weaker than write
       but is expected to be read or read_write.
|}]


let f (a : int ref @ shared) (b : int ref @ corrupted) c =
  let x = match c with true -> a | false -> b in (x : _ @ uncontended)
[%%expect.error {|
File "_", line 1, characters 50-51:
Error: This value is weaker than shared but is expected to be uncontended.
|}]


let f (a : int ref @ shared) (b : int ref @ corrupted) c =
  let x = match c with true -> a | false -> b in (x : _ @ shared)
[%%expect.error {|
File "_", line 1, characters 50-51:
Error: This value is weaker than corrupted
       but is expected to be shared or uncontended.
|}]


#syntax quotations on

(* Quotes: a quote is a closure over the values it uses, and its result is at
   the legacy modes. *)
let _ = <[ fun (x @ local) -> $(ignore <[ x ]>; <[ () ]>) ]>
[%%expect.error {|
File "_", line 1, characters 42-43:
Error: The value x is local to the parent region
       but is expected to be global
         because it is used inside the quoted expression at file "<phrase_33>", line 1, characters 39-46
         which is expected to be global.
|}]


let _ = <[ stack_ (Some 42) ]>
[%%expect.error {|
File "_", line 1, characters 11-27:
Error: This value is local because it is stack_-allocated.
       However, the highlighted expression is expected to be global
         because it is a quoted expression's result and thus always at the legacy modes.
|}]


(* The quote of a computation is once. *)
let _ = (<[ ref 0 ]> : _ @ many)
[%%expect.error {|
File "_", line 1, characters 9-20:
Error: This value is once because it is the quote of a computation.
       However, the highlighted expression is expected to be many.
|}]


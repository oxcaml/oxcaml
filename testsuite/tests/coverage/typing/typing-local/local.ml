(* TEST
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-local/local.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let foo (bar : int -> (int -> int) @ local) =
  let _ = (bar : int -> int -> int) in
  ()
[%%expect.error {|
File "_", line 1, characters 11-14:
Error: The value bar has type int -> (int -> int) @ local
       but an expression was expected of type int -> int -> int
|}]

(*
 * Curried functions and partial application
 *)

(* f4 results in a local value if it is partially applied to two or
   three arguments, because it closes over the locally-allocated
   second argument. Applications to 1 or 4 arguments are not local. *)
let f4 : int -> 'a @ local -> int -> int -> int =
  fun a _ b c -> a + b + c
[%%expect.type {|
val f4 : int -> 'a @ local -> int -> int -> int
|}]

let apply2 x = f4 x x
[%%expect.error {|
File "_", line 1, characters 15-21:
Error: This value is local
       but is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
Hint: This is a partial application
      Adding 2 more arguments will make the value non-local
|}]

module type S = sig val s : string end
[%%expect.type {|
module type S = sig val s : string end
|}]

(* Currently we can't stack-allocate modules, but it's fine to take modules as
   local parameters. *)

let bar ((m : (module S)) @ local) =
  let (module _) = m in
  ()
[%%expect.type {|
val bar : (module S) @ local -> unit
|}]

(* packing is allocation, and we can't construct a global module using local values *)
let bar (m @ local) =
  let module M = (val m : S) in
  (module M : S)
[%%expect.error {|
File "_", line 2, characters 10-11:
Error: Signature mismatch:
       Got local to the parent region
       but expected global
         because it is a module and thus needs to be allocated on the heap.
|}]

(* Don't escape through a generative functor *)
let foo (x @ local) =
  let module Foo () = struct
    let () = print_string !x
  end in
  let module _ = Foo() in
  ()
[%%expect.error {|
File "_", line 2, characters 27-28:
Error: The value x is local to the parent region
       but is expected to be global
         because it is used inside the functor at file "<phrase_6>", lines 1-3, characters 17-5
         which is expected to be global
         because modules always need to be allocated on the heap.
|}]

(* Don't escape through a class method *)
let foo (x @ local) =
  let module M = struct
    class c = object
      method m = !x
    end
  end in new c
[%%expect.error {|
File "_", line 3, characters 18-19:
Error: The value x is local to the parent region
       but is expected to be global
         because it is used in a class (at file "<phrase_7>", lines 2-4, characters 14-7).
|}]

(* Cannot call local values in tail calls *)
let foo x =
  let r = stack_ { contents = x } in
  let (foo @ local) () = r.contents in
  foo ()
[%%expect.error {|
File "_", line 3, characters 2-5:
Error: This value is local
       but is expected to be local to the parent region or global
         because it is the function in a tail call.
|}]

(* variant of above where f is an argument that is local-returning, but does not
   return an allocation *)
let foo g = let () = g () in ()
[%%expect.type {|
val foo : (unit -> unit) -> unit
|}]

let bar (f : _ -> _ @ local) = foo (fun () -> f ())
[%%expect.error {|
File "_", line 1, characters 46-50:
Error: This local-returning application is in a tail position that is not
       enclosed in an exclave_ expression.
|}]

(* Parameter modes must be matched by the type *)
let foo : 'a -> unit = fun (x @ local) -> ()
[%%expect.error {|
File "_", line 1, characters 27-38:
Error: The parameter is local but is expected to be global.
|}]

let rec f1 () = f2 ()
and f2 () : string @ local = exclave_ "hi"
[%%expect.error {|
File "_", line 1, characters 29-42:
Error: The function return is local but is expected to be global.
|}]

let foo : unit -> string = fun () -> exclave_ "hello"
[%%expect.error {|
File "_", line 1, characters 37-53:
Error: This expression is local because it is an exclave,
       but was expected otherwise.
|}]

(* Fields have the same mode unless they are global or mutable *)
type 'a imm = { imm : 'a }
[%%expect.type {|
type 'a imm = { imm : 'a; }
|}]
type 'a mut = { mutable mut : 'a }
[%%expect.type {|
type 'a mut = { mutable mut : 'a; }
|}]
type 'a gbl = { gbl : 'a @@ global }
[%%expect.type {|
type 'a gbl = { gbl : 'a @@ global; }
|}]

let foo y =
  let x = stack_ { imm = y } in
  x.imm
[%%expect.error {|
File "_", line 2, characters 2-7:
Error: This value is local
         because it is the field imm of the record at file "<phrase_17>", line 2, characters 2-3
         which is local because it is stack_-allocated.
       However, the highlighted expression is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]

let foo (x @ local) =
  match x with
  | 'a'..'e' as y -> escape y
  | _ -> ()
[%%expect.warn {|
File "_", line 2, characters 16-17:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.error {|
File "_", line 2, characters 21-27:
Error: Unbound value escape
|}]

let foo (x @ local) =
  match x with
  | `Foo as y -> escape y
  | _ -> ()
[%%expect.warn {|
File "_", line 2, characters 12-13:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.error {|
File "_", line 2, characters 17-23:
Error: Unbound value escape
|}]

type foo = [`Foo | `Bar]
[%%expect.type {|
type foo = [ `Bar | `Foo ]
|}]

let foo (x @ local) =
  match x with
  | #foo as y -> escape y
[%%expect.warn {|
File "_", line 2, characters 12-13:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.error {|
File "_", line 2, characters 17-23:
Error: Unbound value escape
|}]

module Opt32 : sig external add : (int32[@local_opt]) -> (int32[@local_opt]) -> (int32[@local_opt]) = "%int32_add" end = Int32
[%%expect.type {|
module Opt32 :
  sig
    external add :
      (int32 [@local_opt]) -> (int32 [@local_opt]) -> (int32 [@local_opt])
      = "%int32_add"
  end
|}]
module Bad32_2 : sig val add : int32 @ local -> int32 @ local -> int32 end =
  Opt32
[%%expect.error {|
File "_", line 1, characters 2-7:
Error: Signature mismatch:
       Modules do not match:
         sig
           external add :
             (int32 [@local_opt]) ->
             (int32 [@local_opt]) -> (int32 [@local_opt]) = "%int32_add"
         end
       is not included in
         sig val add : int32 @ local -> int32 @ local -> int32 end
       Values do not match:
         external add :
           (int32 [@local_opt]) ->
           (int32 [@local_opt]) -> (int32 [@local_opt]) = "%int32_add"
       is not included in
         val add : int32 @ local -> int32 @ local -> int32
       The type
         int32 @ local forkable unyielding ->
         int32 @ local forkable unyielding -> int32 @ local forkable
         unyielding
       is not compatible with the type
         int32 @ local -> int32 @ local -> int32
       Type
         int32 @ local forkable unyielding -> int32 @ local forkable
         unyielding
       is not compatible with type int32 @ local -> int32
       The return mode was expected to be global but is local
       File "<phrase_23>", line 1, characters 21-70: Expected declaration
       File "<phrase_22>", line 1, characters 19-114: Actual declaration
|}]

module M = struct
  let (Some z, _, _) | (None, Some z, _)
      | (None, None, z) = (Some (ref 0), (stack_ (Some (ref 0))), (ref 0))
end
[%%expect.error {|
File "_", line 1, characters 12-13:
Error: The expression is local
         because it is contained (via constructor Some) in the value at file "<phrase_24>", line 1, characters 30-36
         which is local because it is stack_-allocated.
       However, the expression highlighted is expected to be global
         because it is the value z in the structure at file "<phrase_24>", lines 1-2, characters 2-74
         which is expected to be global
         because modules always need to be allocated on the heap.
|}]

let foo f = (f : string -> float :> string @ local -> float @ local)
[%%expect.error {|
File "_", line 1, characters 12-68:
Error: Type string -> float is not a subtype of
         string @ local -> float @ local
|}]

let foo f = ignore (f :> string -> float); ()
[%%expect.type {|
val foo : (string -> float) -> unit
|}]

type 'a inv = Inv of ('a -> 'a)
[%%expect.type {|
type 'a inv = Inv of ('a -> 'a)
|}]
type 'a co = Co of 'a
[%%expect.type {|
type 'a co = Co of 'a
|}]
type 'a contra = Contra of ('a -> int)
[%%expect.type {|
type 'a contra = Contra of ('a -> int)
|}]
type 'a bi = Bi
[%%expect.type {|
type 'a bi = Bi
|}]

module F (X : sig val foo : (float -> string) inv end) : sig
  val foo : (float -> string @ local) inv
end = X
[%%expect.error {|
File "_", line 2, characters 6-7:
Error: Signature mismatch:
       Modules do not match:
         sig val foo : (float -> string) inv end
       is not included in
         sig val foo : (float -> string @ local) inv end
       Values do not match:
         val foo : (float -> string) inv
       is not included in
         val foo : (float -> string @ local) inv
       The type (float -> string) inv is not compatible with the type
         (float -> string @ local) inv
       Type float -> string is not compatible with type
         float -> string @ local
       The return mode was expected to be global but is local
       File "<phrase_31>", line 1, characters 2-41: Expected declaration
       File "<phrase_31>", line 1, characters 18-49: Actual declaration
|}]

module F (X : sig val foo : (float -> string) contra end) : sig
  val foo : (float -> string @ local) contra
end = X
[%%expect.error {|
File "_", line 2, characters 6-7:
Error: Signature mismatch:
       Modules do not match:
         sig val foo : (float -> string) contra end
       is not included in
         sig val foo : (float -> string @ local) contra end
       Values do not match:
         val foo : (float -> string) contra
       is not included in
         val foo : (float -> string @ local) contra
       The type (float -> string) contra is not compatible with the type
         (float -> string @ local) contra
       Type float -> string is not compatible with type
         float -> string @ local
       The return mode was expected to be global but is local
       File "<phrase_32>", line 1, characters 2-44: Expected declaration
       File "<phrase_32>", line 1, characters 18-52: Actual declaration
|}]

module F (X : sig val foo : (float -> string @ local) bi end) : sig
  val foo : (float -> string) bi
end = X
[%%expect.type {|
module F :
  functor (X : sig val foo : (float -> string @ local) bi end) ->
    sig val foo : (float -> string) bi end
|}]

(*
 * constructor arguments global
 *)

(* Global argument are preserved in module inclusion *)
module M : sig
  type t = Bar of int * string @@ global
end = struct
  type t = Bar of int * string
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Bar of int * string end
       is not included in
         sig type t = Bar of int * string @@ global end
       Type declarations do not match:
         type t = Bar of int * string
       is not included in
         type t = Bar of int * string @@ global
       Constructors do not match:
         Bar of int * string
       is not the same as:
         Bar of int * string @@ global
       Modality mismatch at argument position 2:
       The second is global and the first is not.
       File "<phrase_34>", line 1, characters 2-40: Expected declaration
       File "<phrase_34>", line 3, characters 2-30: Actual declaration
|}]

(* Illegal: the expected mode is global *)
let f () = exclave_ ((fun x y -> x + y) : (_ -> _))
[%%expect.error {|
File "_", line 1, characters 21-39:
Error: This function or one of its parameters escape their region
       when it is partially applied.
|}]
;;

let foo () =
  let _bar : int -> int -> int = stack_ (fun x y -> x + y) in
  ()
[%%expect.error {|
File "_", line 1, characters 40-58:
Error: The allocation is local because it is stack_-allocated.
       However, the allocation highlighted is expected to be global.
|}]
;;

type f = string @ local local -> string
[%%expect.error {|
File "_", line 1, characters 24-29:
Error: The locality axis has already been specified.
|}]

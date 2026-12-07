(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ('a, 'b) bar0 = Bar0 of 'a * 'b
type bar = (int, string) bar0

type ('a, 'b) foo0 = {
  x : 'a;
  y : 'b;
}
type foo = (int, string) foo0
[%%expect.type {|
type ('a, 'b) bar0 = Bar0 of 'a * 'b
type bar = (int, string) bar0
type ('a, 'b) foo0 = { x : 'a; y : 'b; }
type foo = (int, string) foo0
|}]

(* mode crosing is implemented at several points
   in the type checker corresponding to the
   following tests *)

(* We are very stingy in the following when giving
   type annotation because we want to control type
   information precisely, so that the examples behave
   in expected way only for supposed reasons. *)

(* A single modification of `type_argument`
   enables mode crossing at the following points,
   all depending on the expected type *)

(* 1. function argument crosses mode at application   *)
let f' x = x + 1
[%%expect.type {|
val f' : int -> int
|}]

let f : _ @ local -> _ =
  fun n -> f' n
[%%expect.type {|
val f : int @ local -> int
|}]

(* As comparison, string won't cross modes *)
let f' x = x ^ "hello"
[%%expect.type {|
val f' : string -> string
|}]

let f : _ @ local -> _ =
  fun x -> f' x
[%%expect.error {|
Line 2, characters 14-15:
2 |   fun x -> f' x
                  ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* 2. constructor argument crosses mode at construction *)
let f : _ @ local -> bar =
    fun n -> Bar0 (n, "hello")
[%%expect.type {|
val f : int @ local -> bar
|}]

let f : _ @ local -> bar =
  fun n -> Bar0 (42, n)
[%%expect.error {|
Line 2, characters 21-22:
2 |   fun n -> Bar0 (42, n)
                         ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is contained (via constructor "Bar0") in the value at line 2, characters 11-23
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

(* 3. record field crosses mode at construction *)
let f : _ @ local -> foo =
  fun n -> {x = n; y = "hello"}
[%%expect.type {|
val f : int @ local -> foo
|}]

let f : _ @ local -> foo =
  fun n -> {x = 42; y = n}
[%%expect.error {|
Line 2, characters 24-25:
2 |   fun n -> {x = 42; y = n}
                            ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is the field "y" of the record at line 2, characters 11-26
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

(* 4. expression crosses mode when being constrained *)
let f : _ @ local -> _ =
  fun n -> (n : int)
[%%expect.type {|
val f : int @ local -> int
|}]

let f : _ @ local -> _ =
  fun n -> (n : string)
[%%expect.error {|
Line 2, characters 12-13:
2 |   fun n -> (n : string)
                ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* 5. polymorphic variant arguments crosses mode on construction*)
let f : _ @ local -> [> `Number of int] =
  fun n -> `Number n
[%%expect.type {|
val f : int @ local -> [> `Number of int ]
|}]

let f : _ @ local -> [> `Text of string] =
  fun n -> `Text n
[%%expect.error {|
Line 2, characters 17-18:
2 |   fun n -> `Text n
                     ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* tuple elements crosses mode at construction *)
let f : _ @ local -> int * int =
  fun n -> (n, n)
[%%expect.type {|
val f : int @ local -> int * int
|}]

let f : _ @ local -> string * string =
  fun n -> (n, n)
[%%expect.error {|
Line 2, characters 12-13:
2 |   fun n -> (n, n)
                ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 2, characters 11-17
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

(* array elements crosses mode at construction *)
let f : _ @ local -> int array =
  fun n -> [|n; n|]
[%%expect.type {|
val f : int @ local -> int array
|}]

let f: _ @ local -> string array =
  fun n -> [|n; n|]
[%%expect.error {|
Line 2, characters 13-14:
2 |   fun n -> [|n; n|]
                 ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element (with some modality) of the array at line 2, characters 11-19.
|}]
[%%expect.type {|
|}]

(* after discussion with sdolan, we agree that
  the following cannot type check because of lock;
  lazy is not commonly used anyway. *)
let f: _ @ local -> int lazy_t =
  fun n -> lazy n
[%%expect.error {|
Line 2, characters 16-17:
2 |   fun n -> lazy n
                    ^
Error: The value "n" is "local" to the parent region
       but is expected to be "global"
         because it is used inside the lazy expression at line 2, characters 11-17
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

(* record field crosses mode at projection  *)
let f : foo @ local -> _  =
  fun r -> r.x
[%%expect.type {|
val f : foo @ local -> int
|}]

let f : foo @ local -> _ =
  fun r -> r.y
[%%expect.error {|
Line 2, characters 11-14:
2 |   fun r -> r.y
               ^^^
Error: This value is "local" to the parent region
         because it is the field "y" of the record at line 2, characters 11-12
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

(* the expected type is not considered when mode crossing the result of
pexp_field. However, upon function definition, the expected type of
the body will be used to mode cross *)
let f : _ @ local -> int =
  fun r -> r.x
[%%expect.type {|
val f : (int, 'a) foo0 @ local -> int
|}]

(* expression crosses mode when prefixed with local_ *)
let g : int -> int
  = fun x -> x + 42

let f : _ -> int =
  fun () ->
     g (42 : @ local)
[%%expect.type {|
val g : int -> int
val f : unit -> int
|}]

let g : string -> string
  = fun y -> y ^ "hello"

let f : _ -> string =
  fun () ->
    g ("world" : @ local)

[%%expect.error {|
Line 6, characters 6-25:
6 |     g ("world" : @ local)
          ^^^^^^^^^^^^^^^^^^^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
val g : string -> string
|}]

(* the result of function application crosses mode *)
let f : _ -> _ @ local =
  fun () -> exclave_ 42
[%%expect.type {|
val f : unit -> int @ local
|}]

let g : _ -> _ =
  fun () -> let x = f () in x
[%%expect.type {|
val g : unit -> int
|}]

let f : _ -> _ @ local =
  fun () -> exclave_ "hello"
[%%expect.type {|
val f : unit -> string @ local
|}]

let g : _ -> _ =
  fun () -> let x = f () in x
[%%expect.error {|
Line 2, characters 28-29:
2 |   fun () -> let x = f () in x
                                ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* constructor argument crosses modes upon pattern matching *)
let f : bar @ local -> _ =
  fun b ->
    match b with
    | Bar0 (x, _) -> x
[%%expect.type {|
val f : bar @ local -> int
|}]

(* This example is identical to the last one,
   except the type annotation. *)
(* This example works because function body
   crosses modes based on its expected type *)
let f : _ @ local -> int =
  fun b ->
    match b with
    | Bar0 (x, _) -> x
[%%expect.type {|
val f : (int, 'a) bar0 @ local -> int
|}]

let f : bar @ local -> _ =
  fun b ->
    match b with
    | Bar0 (_, y) -> y
[%%expect.error {|
Line 4, characters 21-22:
4 |     | Bar0 (_, y) -> y
                         ^
Error: This value is "local" to the parent region
         because it is contained (via constructor "Bar0") in the value at line 4, characters 6-17
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

(* record fields crosses modes upon pattern matching *)
let f : foo @ local -> _ =
  fun r ->
  match r with
  | {x; _} -> x
[%%expect.type {|
val f : foo @ local -> int
|}]

(* this example works again because function body crosses modes
   based on its expected type *)
let f : _ @ local -> int =
  fun r ->
  match r with
  | {x; _} -> x
[%%expect.type {|
val f : (int, 'a) foo0 @ local -> int
|}]

let f : foo @ local -> _ =
  fun r ->
    match r with
    | {y; _} -> y
[%%expect.error {|
Line 4, characters 16-17:
4 |     | {y; _} -> y
                    ^
Error: This value is "local" to the parent region
         because it is the field "y" of the record at line 4, characters 6-12
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

(* constraint crosses modes upon pattern matching  *)
let f : _ @ local -> _ =
  fun (x : int) -> x
[%%expect.type {|
val f : int @ local -> int
|}]

let f : _ @ local -> _ =
  fun (x : string) -> x
[%%expect.error {|
Line 2, characters 22-23:
2 |   fun (x : string) -> x
                          ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.type {|
|}]


(* Following tests immediacy detection,
   given by goldfirere *)
module M : sig
  type t [@@immediate]
end = struct
  type t = int
end

type t2 = { x : int } [@@unboxed]

let f : _ @ local -> M.t =
  fun x -> x

let f : _ @ local -> t2 =
  fun x -> x
[%%expect.type {|
module M : sig type t : immediate end
type t2 = { x : int; } [@@unboxed]
val f : M.t @ local -> M.t
val f : t2 @ local -> t2
|}]

(* This test needs the snapshotting in [type_jkind_purely] to prevent a type error
   from the use of the gadt equation in the inner scope. *)
type _ t_gadt = Int : int t_gadt
type 'a t_rec = { fld : 'a }

let f (type a) (x : a t_gadt) (y : a) =
  match x with
    Int -> { fld = y }.fld
[%%expect.type {|
type _ t_gadt = Int : int t_gadt
type 'a t_rec = { fld : 'a; }
val f : 'a t_gadt -> ('a -> 'a) @ local
|}]

(* Mode crossing in coercing arrow types *)
let foo : int -> int = fun x -> x
[%%expect.type {|
val foo : int -> int
|}]

let foo' : int -> int @ local = fun x -> exclave_ x
[%%expect.type {|
val foo' : int -> int @ local
|}]



let bar (f : int @ local -> int) = f 42
[%%expect.type {|
val bar : (int @ local -> int) -> int
|}]

(* Implicit mode crossing is not good enough *)
let _ = bar foo
[%%expect.error {|
Line 1, characters 12-15:
1 | let _ = bar foo
                ^^^
Error: The value "foo" has type "int -> int"
       but an expression was expected of type "int @ local -> int"
|}]
[%%expect.type {|
|}]

let _ = bar (foo :> int @ local -> int)
[%%expect.type {|
- : int
|}]

let _ = bar (foo : int -> int :> int @ local -> int)
[%%expect.type {|
- : int
|}]

(* Only the RHS type of :> is looked at for mode crossing *)
let _ = bar (foo : int -> int :> _ @ local -> _)
[%%expect.error {|
Line 1, characters 12-48:
1 | let _ = bar (foo : int -> int :> _ @ local -> _)
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Type "int -> int" is not a subtype of "'a @ local -> 'b"
|}]
[%%expect.type {|
|}]


(* An example: the RHS allows mode crossing but the LHS doesn't *)
let foo = function
  | `A -> ()
  | `B (s : string) -> ()
[%%expect.type {|
val foo : [< `A | `B of string ] -> unit
|}]

let foo_ = (foo : [`A | `B of string] -> unit :> [`A] @ local -> unit)
[%%expect.type {|
val foo_ : [ `A ] @ local -> unit
|}]

let foo_ = (foo : [`A | `B of string] -> unit :> [`B of string] @ local -> unit)
[%%expect.error {|
Line 1, characters 11-80:
1 | let foo_ = (foo : [`A | `B of string] -> unit :> [`B of string] @ local -> unit)
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Type "[ `A | `B of string ] -> unit" is not a subtype of
         "[ `B of string ] @ local -> unit"
|}]
[%%expect.type {|
|}]

(* You can't erase the info that a function might allocate in parent region *)
let _ = bar (foo' :> int @ local -> int)
[%%expect.error {|
Line 1, characters 12-40:
1 | let _ = bar (foo' :> int @ local -> int)
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Type "int -> int @ local" is not a subtype of "int @ local -> int"
|}]
[%%expect.type {|
|}]

(* Testing mode crossing in [enlarge_type] *)
module M : sig
  val foo : (int -> unit) -> (int @ local -> unit)
end = struct
  let foo f = (f :> int @ local -> unit)
end
[%%expect.type {|
module M : sig val foo : (int -> unit) -> int @ local -> unit end
|}]

(* Same, but in opposite variance.
   The following coercion is still strenghthening *)
module M : sig
  val foo : ((int @ local -> int) -> unit) -> ((int -> int) -> unit)
end = struct
  let foo f = (f :> (int -> int) -> unit)
end
[%%expect.type {|
module M :
  sig val foo : ((int @ local -> int) -> unit) -> (int -> int) -> unit end
|}]

(* Mode crossing at identifiers - in the following, x and y are added to the
environment at mode local, but they cross to global when they are refered to
again. Note that ref is polymorphic and thus doesn't trigger crossing. *)
let foo () =
  let x, y = stack_ (42, 24) in
  let _ = ref x, ref y in
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

(* Values crosses modes when pattern-matching, an implication is that, closing
   over [local int] won't force the closure to be [local]. *)
let foo (x : int @ local) =
  let bar y = x + y in
  ref bar
[%%expect.type {|
val foo : int @ local -> (int -> int) ref
|}]

(* Functional record update allows mode-crossing on kept fields *)
type r = { foo: int ref; bar: int; mutable baz: int; qux : int ref @@ global }
let f (orig @ local) = { orig with foo = ref 42; baz = 42 }
[%%expect.type {|
type r = {
  foo : int ref;
  bar : int;
  mutable baz : int;
  qux : int ref @@ global;
}
val f : r @ local -> r
|}]

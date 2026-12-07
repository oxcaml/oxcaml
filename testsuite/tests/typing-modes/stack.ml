(* TEST
flags += "-extension comprehensions";
stack-allocation;
oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let ignore_local : 'a @ local -> unit = fun _ -> ()
[%%expect.type {|
val ignore_local : 'a @ local -> unit
|}]

let f = ref (stack_ fun x -> x)
[%%expect.error {|
Line 1, characters 12-31:
1 | let f = ref (stack_ fun x -> x)
                ^^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

let f = ref (stack_ (42, 42))
[%%expect.error {|
Line 1, characters 12-29:
1 | let f = ref (stack_ (42, 42))
                ^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

let f () =
  let g = stack_ ((42, 42) : _ @ global ) in
  ()
[%%expect.error {|
Line 2, characters 18-26:
2 |   let g = stack_ ((42, 42) : _ @ global ) in
                      ^^^^^^^^
Error: The allocation is "local" because it is "stack_"-allocated.
       However, the allocation highlighted is expected to be "global".
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let g = stack_ ((42, 42) : _ @ global ) in
          ^
Warning 26 [unused-var]: unused variable "g".
|}]
[%%expect.type {|
|}]

let f () =
  let g = ref (stack_ ((42, 42) : _ @ global )) in
  ()
[%%expect.error {|
Line 2, characters 14-47:
2 |   let g = ref (stack_ ((42, 42) : _ @ global )) in
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let g = ref (stack_ ((42, 42) : _ @ global )) in
          ^
Warning 26 [unused-var]: unused variable "g".
|}]
[%%expect.type {|
|}]

let f () =
  let g = stack_ (fun x y -> x : 'a -> 'a -> 'a) in
  ()
[%%expect.error {|
Line 2, characters 18-30:
2 |   let g = stack_ (fun x y -> x : 'a -> 'a -> 'a) in
                      ^^^^^^^^^^^^
Error: The allocation is "local" because it is "stack_"-allocated.
       However, the allocation highlighted is expected to be "global".
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let g = stack_ (fun x y -> x : 'a -> 'a -> 'a) in
          ^
Warning 26 [unused-var]: unused variable "g".
|}]
[%%expect.type {|
|}]

let f () =
  let g = ref (stack_ (fun x y -> x : 'a -> 'a -> 'a)) in
  ()
[%%expect.error {|
Line 2, characters 14-54:
2 |   let g = ref (stack_ (fun x y -> x : 'a -> 'a -> 'a)) in
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let g = ref (stack_ (fun x y -> x : 'a -> 'a -> 'a)) in
          ^
Warning 26 [unused-var]: unused variable "g".
|}]
[%%expect.type {|
|}]


let f = ref (stack_ (2, 3))
[%%expect.error {|
Line 1, characters 12-27:
1 | let f = ref (stack_ (2, 3))
                ^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

let f = ignore_local (stack_ (2, 3))
[%%expect.type {|
val f : unit
|}]

type t = Foo | Bar of int

let f = ref (stack_ Foo)
[%%expect.error {|
Line 3, characters 20-23:
3 | let f = ref (stack_ Foo)
                        ^^^
Error: This expression is not an allocation site.
|}]
[%%expect.type {|
type t = Foo | Bar of int
|}]

let f = ref (stack_ (Bar 42))
[%%expect.error {|
Line 1, characters 12-29:
1 | let f = ref (stack_ (Bar 42))
                ^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

let f = ignore_local (stack_ (Bar 42))
[%%expect.type {|
val f : unit
|}]

let f = ref (stack_ `Foo)
[%%expect.error {|
Line 1, characters 20-24:
1 | let f = ref (stack_ `Foo)
                        ^^^^
Error: This expression is not an allocation site.
|}]
[%%expect.type {|
|}]

let f = ref (stack_ (`Bar 42))
[%%expect.error {|
Line 1, characters 12-30:
1 | let f = ref (stack_ (`Bar 42))
                ^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

let f = ignore_local (stack_ (`Bar 42))
[%%expect.type {|
val f : unit
|}]

type r = {x : string} [@@unboxed]

let f = ref (stack_ {x = "hello"})
[%%expect.error {|
Line 3, characters 20-33:
3 | let f = ref (stack_ {x = "hello"})
                        ^^^^^^^^^^^^^
Error: This expression is not an allocation site.
|}]
[%%expect.type {|
type r = { x : string; } [@@unboxed]
|}]

type r = {x : string}

let f = ref (stack_ {x = "hello"})
[%%expect.error {|
Line 3, characters 12-34:
3 | let f = ref (stack_ {x = "hello"})
                ^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
type r = { x : string; }
|}]

let f = ignore_local (stack_ {x = "hello"})
[%%expect.type {|
val f : unit
|}]

type r = {x : float; y : string}

let f (r : r) = ref (stack_ r.x)
[%%expect.error {|
Line 3, characters 28-31:
3 | let f (r : r) = ref (stack_ r.x)
                                ^^^
Error: This expression is not an allocation site.
|}]
[%%expect.type {|
type r = { x : float; y : string; }
|}]

type r = {x : float; y : float}
let f (r : r) = ref (stack_ r.x)
[%%expect.error {|
Line 2, characters 20-32:
2 | let f (r : r) = ref (stack_ r.x)
                        ^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
type r = { x : float; y : float; }
|}]

let f (r : r) = ignore_local (stack_ r.x) [@nontail]
[%%expect.type {|
val f : r -> unit
|}]

let f = ref (stack_ [| 42; 56 |])
[%%expect.error {|
Line 1, characters 12-33:
1 | let f = ref (stack_ [| 42; 56 |])
                ^^^^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

let f = ignore_local (stack_ [| 42; 56 |])
[%%expect.type {|
val f : unit
|}]

(* tail-position stack_ does not indicate local-returning *)
let f () = stack_ (3, 5)
[%%expect.error {|
Line 1, characters 11-24:
1 | let f () = stack_ (3, 5)
               ^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let f () = exclave_ stack_ (3, 5)
[%%expect.type {|
val f : unit -> int * int @ local
|}]

let f () =
    let g = stack_ fun x -> x in
    g 42
[%%expect.error {|
Line 3, characters 4-5:
3 |     g 42
        ^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it is the function in a tail call.
|}]
[%%expect.type {|
|}]

let f () =
    (stack_ fun x -> x) 42
[%%expect.error {|
Line 2, characters 4-23:
2 |     (stack_ fun x -> x) 42
        ^^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it is the function in a tail call.
|}]
[%%expect.type {|
|}]

let f () =
    List.length (stack_ [1; 2; 3])
[%%expect.error {|
Line 2, characters 16-34:
2 |     List.length (stack_ [1; 2; 3])
                    ^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

let f2 () =
    let _ = List.length (stack_ [1; 2; 3]) in
    42
[%%expect.error {|
Line 2, characters 24-42:
2 |     let _ = List.length (stack_ [1; 2; 3]) in
                            ^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

let f3 () =
    let g _ = 42 in
    g (stack_ [1; 2; 3])
[%%expect.error {|
Line 3, characters 6-24:
3 |     g (stack_ [1; 2; 3])
          ^^^^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it is an argument in a tail call.
|}]
[%%expect.type {|
|}]

let f4 (x @ local) =
    List.length x
[%%expect.error {|
Line 2, characters 16-17:
2 |     List.length x
                    ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* Allocations that are not supported for stack *)
let f () = stack_ [i for i = 0 to 9]
[%%expect.error {|
Line 1, characters 18-36:
1 | let f () = stack_ [i for i = 0 to 9]
                      ^^^^^^^^^^^^^^^^^^
Error: Stack allocating list comprehensions is not yet supported;
       they are currently always heap allocated.
|}]
[%%expect.type {|
|}]

let f () = stack_ [|i for i = 0 to 9|]
[%%expect.error {|
Line 1, characters 18-38:
1 | let f () = stack_ [|i for i = 0 to 9|]
                      ^^^^^^^^^^^^^^^^^^^^
Error: Stack allocating array comprehensions is not yet supported;
       they are currently always heap allocated.
|}]
[%%expect.type {|
|}]

class foo cla = object end

let f () = stack_ (new cla)
[%%expect.error {|
Line 3, characters 23-26:
3 | let f () = stack_ (new cla)
                           ^^^
Error: Unbound class "cla"
|}]
[%%expect.type {|
class foo : 'a -> object  end
|}]

class foo cla = object method bar = stack_ {< >} end
[%%expect.error {|
Line 1, characters 43-48:
1 | class foo cla = object method bar = stack_ {< >} end
                                               ^^^^^
Error: Stack allocating objects is not yet supported;
       they are currently always heap allocated.
|}]
[%%expect.type {|
|}]

let f() = stack_ (object end)
[%%expect.error {|
Line 1, characters 17-29:
1 | let f() = stack_ (object end)
                     ^^^^^^^^^^^^
Error: Stack allocating objects is not yet supported;
       they are currently always heap allocated.
|}]
[%%expect.type {|
|}]

let f() = stack_ (lazy "hello")
[%%expect.error {|
Line 1, characters 17-31:
1 | let f() = stack_ (lazy "hello")
                     ^^^^^^^^^^^^^^
Error: Stack allocating lazy expressions is not yet supported;
       they are currently always heap allocated.
|}]
[%%expect.type {|
|}]

module M = struct end
module type S = sig end

let f() = stack_ (module M : S)
[%%expect.error {|
Line 4, characters 17-31:
4 | let f() = stack_ (module M : S)
                     ^^^^^^^^^^^^^^
Error: Stack allocating modules is not yet supported;
       they are currently always heap allocated.
|}]
[%%expect.type {|
module M : sig end
module type S = sig end
|}]

let f() = stack_ 42
[%%expect.error {|
Line 1, characters 17-19:
1 | let f() = stack_ 42
                     ^^
Error: Stack allocating literals is not supported;
       they are not allocated at runtime.
|}]
[%%expect.type {|
|}]

let f() = stack_ "hello"
[%%expect.error {|
Line 1, characters 17-24:
1 | let f() = stack_ "hello"
                     ^^^^^^^
Error: Stack allocating literals is not supported;
       they are not allocated at runtime.
|}]
[%%expect.type {|
|}]

let f() = stack_ [%src_pos]
[%%expect.error {|
Line 1, characters 17-27:
1 | let f() = stack_ [%src_pos]
                     ^^^^^^^^^^
Error: Stack allocating source position literals is not supported;
       they are not allocated at runtime.
|}]
[%%expect.type {|
|}]

let f() = stack_ #()
[%%expect.error {|
Line 1, characters 17-20:
1 | let f() = stack_ #()
                     ^^^
Error: Stack allocating unboxed unit literals is not supported;
       they are not allocated at runtime.
|}]
[%%expect.type {|
|}]

let f() = stack_ #true
[%%expect.error {|
Line 1, characters 17-22:
1 | let f() = stack_ #true
                     ^^^^^
Error: Stack allocating unboxed boolean literals is not supported;
       they are not allocated at runtime.
|}]
[%%expect.type {|
|}]

(* stack_ works shallowly *)
let f () =
  let r = ref "hello" in
  let _ = stack_ (r.contents, r.contents) in
  r.contents
[%%expect.type {|
val f : unit -> string
|}]

let f () =
  let r = "hello" in
  let _ = stack_ (r, r) in
  r
[%%expect.type {|
val f : unit -> string
|}]

type t = { x : int list; y : int list @@ global }

let mk () =
  let r = stack_ { x = [1;2;3]; y = [4;5;6] } in
  r.y
[%%expect.type {|
type t = { x : int list; y : int list @@ global; }
val mk : unit -> int list
|}]

let mk () =
  let r = stack_ { x = [1;2;3]; y = [4;5;6] } in
  r.x
[%%expect.error {|
Line 3, characters 2-5:
3 |   r.x
      ^^^
Error: This value is "local"
         because it is the field "x" of the record at line 3, characters 2-3
         which is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

(* Testing primitives *)
external fst : ('a * 'b[@local_opt]) -> ('a[@local_opt]) = "%field0_immut"
external ref : 'a -> ('a ref[@local_opt]) = "%makemutable"
external ref_heap : 'a -> 'a ref = "%makemutable"
external ref_stack : 'a -> 'a ref @ local = "%makemutable"
external id : 'a -> 'a = "%identity"
external c_func : 'a -> 'a = "foo"
[%%expect.type {|
external fst : ('a * 'b [@local_opt]) -> ('a [@local_opt]) = "%field0_immut"
external ref : 'a -> ('a ref [@local_opt]) = "%makemutable"
external ref_heap : 'a -> 'a ref = "%makemutable"
external ref_stack : 'a -> 'a ref @ local = "%makemutable"
external id : 'a -> 'a = "%identity"
external c_func : 'a -> 'a = "foo"
|}]

let foo () =
  let _ = stack_ (fst (42, 24)) in
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

let foo () =
  let _ = stack_ (c_func 52) in
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

let foo () =
  let _ = stack_ (ref_heap 52) in
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

let foo () =
  let _ = stack_ (ref_stack 52) in
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

let foo () =
  let _ = stack_ (ref 52) in
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

(* %identity, while appearing to be a primitive, doesn't translate to lambda primitive. *)
let foo () =
  let _ = stack_ (id 42) in
  ()
[%%expect.error {|
Line 2, characters 17-24:
2 |   let _ = stack_ (id 42) in
                     ^^^^^^^
Error: This cannot be marked as stack_, because it is either not a primitive,
       or the primitive does not allocate.
|}]
[%%expect.type {|
val foo : unit -> unit
|}]

(* [stack_] on recursive closures *)
let f x =
  let rec g = stack_ (fun n -> if n = 0 then x else g (n - 1)) in
  let r = g 10 in
  ignore_local g;
  r
[%%expect.type {|
val f : 'a -> 'a
|}]

let f x =
  let rec even = stack_ (fun n -> if n = 0 then x else odd (n - 1))
  and odd = stack_ (fun n -> if n = 0 then not x else even (n - 1)) in
  let r = even 10 in
  ignore_local even;
  ignore_local odd;
  r
[%%expect.type {|
val f : bool -> bool
|}]

(* All the closures of a [let rec] share a mode, so a single [stack_] makes all
   of them local. *)
let f x =
  let rec even = stack_ (fun n -> if n = 0 then x else odd (n - 1))
  and odd = fun n -> if n = 0 then not x else even (n - 1) in
  ref odd
[%%expect.error {|
Line 4, characters 6-9:
4 |   ref odd
          ^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

(* Type information propagates through stack_ (even though the labels are flipped, it
   still type checks). *)
let f () =
  let rec g = stack_ (fun () -> h ~y:1 ~x:2)
  and h = stack_ (fun ~x ~y -> x + y) in
  g () [@nontail]
[%%expect.type {|
val f : unit -> int
|}]

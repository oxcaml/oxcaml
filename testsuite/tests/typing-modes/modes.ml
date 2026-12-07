(* TEST
 flags = "-w -220";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Let bindings *)
let foo : string @ local unique = "hello"
[%%expect.error {|
Line 1, characters 4-7:
1 | let foo : string @ local unique = "hello"
        ^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "foo" in the structure at line 1, characters 0-41
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let foo @ local unique = "hello"
[%%expect.error {|
Line 1, characters 4-7:
1 | let foo @ local unique = "hello"
        ^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "foo" in the structure at line 1, characters 0-32
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let foo : 'a. ('a -> 'a) @ local unique = fun x -> x
[%%expect.error {|
Line 1, characters 4-7:
1 | let foo : 'a. ('a -> 'a) @ local unique = fun x -> x
        ^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "foo" in the structure at line 1, characters 0-52
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let foo : type a. (a -> a) @ unique = fun x -> x
[%%expect.type {|
val foo : 'a -> 'a
|}]

let (x, y) @ local unique = "hello", "world"
[%%expect.error {|
Line 1, characters 5-6:
1 | let (x, y) @ local unique = "hello", "world"
         ^
Error: The expression is "local"
         because it is an element of the tuple at line 1, characters 4-44
         which is "local".
       However, the expression highlighted is expected to be "global"
         because it is the value "x" in the structure at line 1, characters 0-44
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let (x, y) : _ @ local unique = "hello", "world"
[%%expect.error {|
Line 1, characters 5-6:
1 | let (x, y) : _ @ local unique = "hello", "world"
         ^
Error: The expression is "local"
         because it is an element of the tuple at line 1, characters 4-48
         which is "local".
       However, the expression highlighted is expected to be "global"
         because it is the value "x" in the structure at line 1, characters 0-48
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let foo @ foo = "hello"
[%%expect.error {|
Line 1, characters 10-13:
1 | let foo @ foo = "hello"
              ^^^
Error: Unrecognized mode foo.
|}]
[%%expect.type {|
|}]

let foo () =
  let bar @ local local = "hello" in
  ()
[%%expect.error {|
Line 2, characters 18-23:
2 |   let bar @ local local = "hello" in
                      ^^^^^
Error: The locality axis has already been specified.
|}]
[%%expect.type {|
|}]

let foo a b @ local = ("hello" : @ local)
[%%expect.error {|
Line 1, characters 22-41:
1 | let foo a b @ local = ("hello" : @ local)
                          ^^^^^^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let foo = fun a b @ local -> ("hello" : @ local)
[%%expect.error {|
Line 1, characters 29-48:
1 | let foo = fun a b @ local -> ("hello" : @ local)
                                 ^^^^^^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let foo a b @ local = exclave_ "hello"
[%%expect.type {|
val foo : 'a -> ('b -> string @ local) @ local
|}]

let foo = fun a b @ local -> exclave_ "hello"
[%%expect.type {|
val foo : 'a -> ('b -> string @ local) @ local
|}]


let foo a b @ local = (42 : @ local)
[%%expect.error {|
Line 1, characters 22-36:
1 | let foo a b @ local = (42 : @ local)
                          ^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let foo = fun a b @ local -> (42 : @ local)
[%%expect.error {|
Line 1, characters 29-43:
1 | let foo = fun a b @ local -> (42 : @ local)
                                 ^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let foo a b : int @ local = (42 : @ local)
[%%expect.type {|
val foo : 'a -> ('b -> int @ local) @ local
|}]

let foo = fun a b @ local -> exclave_ 42
[%%expect.type {|
val foo : 'a -> ('b -> int @ local) @ local
|}]

let foo a b @ local = (42 : @ local)
[%%expect.error {|
Line 1, characters 22-36:
1 | let foo a b @ local = (42 : @ local)
                          ^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let foo = fun a b @ local -> (42 : @ local)
[%%expect.error {|
Line 1, characters 29-43:
1 | let foo = fun a b @ local -> (42 : @ local)
                                 ^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]


(* the return mode annotation is used to interpret the return type annotation, giving the
    expected currying behavior *)
let foo a : (string -> string -> unit) @ local = fun b c -> ()
[%%expect.type {|
val foo : 'a -> (string -> string -> unit) @ local
|}]

(* the return mode annotation overrides the whole-function mode annotation, even when they
    describe different axes. *)
(* CR zqian: this should probably be improved somehow. *)
let bar () = exclave_
  let (foo @ local) a : (string -> string -> unit) @ nonportable = fun b c -> () in
  foo
[%%expect.type {|
val bar : unit -> ('a -> string -> (string -> unit)) @ local
|}]

(* Expressions *)
let foo = ("hello" : _ @ local)
[%%expect.error {|
Line 1, characters 4-7:
1 | let foo = ("hello" : _ @ local)
        ^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "foo" in the structure at line 1, characters 0-31
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

(* this is not mode annotation *)
let foo = ("hello" @ local)
[%%expect.error {|
Line 1, characters 11-18:
1 | let foo = ("hello" @ local)
               ^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "'a list"
|}]
[%%expect.type {|
|}]

(* CR zqian: Support the following in the future. Currently skipped for
  simplicity in the ocamlformat.
let foo ~bar = bar ^ "hello"

let x =
  let bar = "world" in
  foo ~(bar : _ @@ unique)
[%%expect{|
val foo : bar:string -> string = <fun>
Line 5, characters 8-11:
5 |   foo ~(bar : _ @@ unique)
            ^^^
Error: Found a aliased value where a unique value was expected
|}]

let x =
  let bar = "world" in
  foo ~(bar @ unique)
[%%expect{|
Line 3, characters 8-11:
3 |   foo ~(bar @ unique)
            ^^^
Error: Found a aliased value where a unique value was expected
|}]

type r = {a : string; b : string}

let r = {a : _ @@ unique = "hello";
         b : _ @@ once = "world"}
[%%expect{|
type r = { a : string; b : string; }
Line 4, characters 11-32:
4 |          b : _ @@ once = "world"}
               ^^^^^^^^^^^^^^^^^^^^^
Error: Found a once value where a many value was expected
|}]

let r = {a @ unique = "hello";
         b @ once = "world"}
[%%expect{|
Line 2, characters 11-27:
2 |          b @ once = "world"}
               ^^^^^^^^^^^^^^^^
Error: Found a once value where a many value was expected
|}]

let foo () =
  let bar = "hello" in
  let biz = "world" in
  ~(bar:_@@unique), ~(biz:_@@once)
[%%expect{|
Line 4, characters 4-7:
4 |   ~(bar:_@@unique), ~(biz:_@@once)
        ^^^
Error: Found a aliased value where a unique value was expected
|}]


let foo () =
  let bar = "hello" in
  let biz = "world" in
  ~(bar @ unique), ~(biz @ once)
[%%expect{|
Line 4, characters 4-7:
4 |   ~(bar @ unique), ~(biz @ once)
        ^^^
Error: Found a aliased value where a unique value was expected
|}]
*)

(* arrow types *)
type r = string @ local unique once -> string @ local unique once
[%%expect.type {|
type r = string @ local once unique -> string @ local once unique
|}]

type r = string * y:string @ local unique once -> string * w:string @ local once
[%%expect.type {|
type r =
    string * y:string @ local once unique -> string * w:string @ local once
|}]

type r = x:string * y:string @ local unique once -> string * w:string @ local once
[%%expect.type {|
type r =
    x:string * y:string @ local once unique -> string * w:string @ local once
|}]


type r = string @ local foo -> string
[%%expect.error {|
Line 1, characters 24-27:
1 | type r = string @ local foo -> string
                            ^^^
Error: Unrecognized mode foo.
|}]
[%%expect.type {|
|}]

type r = string @ local local -> string
[%%expect.error {|
Line 1, characters 24-29:
1 | type r = string @ local local -> string
                            ^^^^^
Error: The locality axis has already been specified.
|}]
[%%expect.type {|
|}]

(* Mixing legacy and new modes *)
type r = string @ local unique once -> string
[%%expect.type {|
type r = string @ local once unique -> string
|}]

type r = string @ local unique once portable contended -> string
[%%expect.type {|
type r = string @ local once unique portable contended -> string
|}]

type r = string @ local unique once portable contended -> string
[%%expect.type {|
type r = string @ local once unique portable contended -> string
|}]

type r = string @ local unique once nonportable uncontended -> string
[%%expect.type {|
type r = string @ local once unique -> string
|}]


(* modality on constructor arguments and record fields *)

type t = Foo of string @@ global * string @@ global
[%%expect.type {|
type t = Foo of string @@ global * string @@ global
|}]

type t = Foo of string @@ foo
[%%expect.error {|
Line 1, characters 26-29:
1 | type t = Foo of string @@ foo
                              ^^^
Error: Unrecognized modality foo.
|}]
[%%expect.type {|
|}]

type t = Foo of string @@ global global
[%%expect.type {|
type t = Foo of string @@ global
|}]

type r = {
  x : string @@ global
}
[%%expect.type {|
type r = { x : string @@ global; }
|}]

type r = {
  x : string @@ foo
}
[%%expect.error {|
Line 2, characters 16-19:
2 |   x : string @@ foo
                    ^^^
Error: Unrecognized modality foo.
|}]
[%%expect.type {|
|}]

type r = {
  x : string @@ global global
}
[%%expect.type {|
type r = { x : string @@ global; }
|}]

(* [global] implies [aliased]. *)
type r = {
  x : string @@ global aliased
}
[%%expect.type {|
type r = { x : string @@ global; }
|}]

type r = {
  x : string @@ aliased global many
}
[%%expect.type {|
type r = { x : string @@ global many; }
|}]

type r = {
  x : string @@ aliased global many aliased
}
[%%expect.type {|
type r = { x : string @@ global many; }
|}]

type r = Foo of string @@ global aliased many
[%%expect.type {|
type r = Foo of string @@ global many
|}]

(* mutable implies [global many unyielding], and legacy modalities for monadic
   axes. *)
type r = {
  mutable x : string @@ global unyielding aliased many
}
[%%expect.type {|
type r = { mutable x : string; }
|}]


(* patterns *)

let foo ?(x @ local unique once = 42) () = ()
[%%expect.type {|
val foo : ?x:int @ local once unique -> unit -> unit
|}]

let foo ?(x : _ @ local unique once = 42) () = ()
[%%expect.type {|
val foo : ?x:int @ local once unique -> unit -> unit
|}]

let foo ?(x : 'a. ('a -> 'a) @ local unique once) = ()
[%%expect.error {|
Line 1, characters 10-48:
1 | let foo ?(x : 'a. ('a -> 'a) @ local unique once) = ()
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Optional parameters cannot be polymorphic
|}]
[%%expect.type {|
|}]

let foo ?x:((x,y) @ local unique once = (42, 42)) () = ()
[%%expect.type {|
val foo : ?x:int * int @ local once unique -> unit -> unit
|}]

let foo ?x:((x,y) : _ @ local unique once = (42, 42)) () = ()
[%%expect.type {|
val foo : ?x:int * int @ local once unique -> unit -> unit
|}]

let foo ?x:((x,y) : 'a.('a->'a) @ local unique once) () = ()
[%%expect.error {|
Line 1, characters 12-51:
1 | let foo ?x:((x,y) : 'a.('a->'a) @ local unique once) () = ()
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Optional parameters cannot be polymorphic
|}]
[%%expect.type {|
|}]

(* let-bound function *)
(* by default, all strings following @ are parsed as modes, not argument *)
let foo () =
  let bar @ unique local once = () in
  bar
[%%expect.type {|
val foo : unit -> unit
|}]

let foo () =
  let bar @ unique local foo = () in
  bar
[%%expect.error {|
Line 2, characters 25-28:
2 |   let bar @ unique local foo = () in
                             ^^^
Error: Unrecognized mode foo.
|}]
[%%expect.type {|
|}]

let foo () =
  let (bar @ local) a b = () in
  bar 42 24;
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

(*
 * Modification of return modes in argument position
 *)

let use_local (f : (_ -> _ -> _) @ local) x y =
  f x y
let result = use_local (^) "hello" " world"
[%%expect.type {|
val use_local : ('a -> 'b -> 'c) @ local -> 'a -> 'b -> 'c
val result : string
|}]

let use_local_ret (f : _ -> _ @ local) x y =
  let _ = f x in ()
let global_ret : string -> string @ global = fun x -> x
let result = use_local_ret global_ret "hello"
[%%expect.type {|
val use_local_ret : ('a -> 'b @ local) -> 'a -> 'c -> unit
val global_ret : string -> string
val result : '_weak1 -> unit
|}]

let use_global_ret (f : _ -> _ @ global) x = lazy (f x)
let local_ret a = exclave_ (Some a)
let bad_use = use_global_ret local_ret "hello"
[%%expect.error {|
Line 3, characters 29-38:
3 | let bad_use = use_global_ret local_ret "hello"
                                 ^^^^^^^^^
Error: The value "local_ret" has type "'a -> 'a option @ local"
       but an expression was expected of type "'b -> 'c"
|}]
[%%expect.type {|
val use_global_ret : ('a -> 'b) -> 'a -> 'b lazy_t
val local_ret : 'a -> 'a option @ local
|}]

let use_nonportable_ret (f : _ -> (_ -> _) @ nonportable) x y =
  f x y
let portable_ret : string -> (string -> string) @ portable =
  fun x y -> y
let result = use_nonportable_ret portable_ret "hello" " world"
[%%expect.type {|
val use_nonportable_ret : ('a -> 'b -> 'c) -> 'a -> 'b -> 'c
val portable_ret : string -> (string -> string) @ portable
val result : string
|}]

let use_portable_ret (f : _ -> (_ -> _) @ portable) x y =
  lazy ((f x) y)
let nonportable_ret : string -> (string -> string) @ nonportable =
  fun x y -> x ^ y
let bad_use = use_portable_ret nonportable_ret "hello" " world"
[%%expect.error {|
Line 5, characters 31-46:
5 | let bad_use = use_portable_ret nonportable_ret "hello" " world"
                                   ^^^^^^^^^^^^^^^
Error: The value "nonportable_ret" has type "string -> string -> string"
       but an expression was expected of type "'a -> ('b -> 'c) @ portable"
|}]
[%%expect.type {|
val use_portable_ret : ('a -> ('b -> 'c) @ portable) -> 'a -> 'b -> 'c lazy_t
val nonportable_ret : string -> string -> string
|}]

let use_contended_ret (f : _ -> _ @ contended) x =
  let _ = f x in ()
let uncontended_ret : string -> string @ uncontended =
  fun x -> x
let result = use_contended_ret uncontended_ret "hello"
[%%expect.type {|
val use_contended_ret : ('a -> 'b @ contended) -> 'a -> unit
val uncontended_ret : string -> string
val result : unit
|}]

let use_uncontended_ret (f : _ -> _ @ uncontended) x =
  let _ = f x in ()
let contended_ret : string -> string @ contended =
  fun x -> x
let bad_use = use_uncontended_ret contended_ret "hello"
[%%expect.error {|
Line 5, characters 34-47:
5 | let bad_use = use_uncontended_ret contended_ret "hello"
                                      ^^^^^^^^^^^^^
Error: The value "contended_ret" has type "string -> string @ contended"
       but an expression was expected of type "'a -> 'b"
|}]
[%%expect.type {|
val use_uncontended_ret : ('a -> 'b) -> 'a -> unit
val contended_ret : string -> string @ contended
|}]

(*
 * Modification of parameter modes in argument position
 *)

let use_local (f : (_ -> _ -> _) @ local) x y =
  f x y
let use_global (f : _ -> _ -> _) x y = f x y

let foo x y = x +. y
let bar (x @ local) (y @ local) = let _ = x +. y in ()

let result = use_local foo 1. 2.
[%%expect.type {|
val use_local : ('a -> 'b -> 'c) @ local -> 'a -> 'b -> 'c
val use_global : ('a -> 'b -> 'c) -> 'a -> 'b -> 'c
val foo : float -> float -> float
val bar : float @ local -> float @ local -> unit
val result : float
|}]

let result = use_local bar 1. 2.
[%%expect.type {|
val result : unit
|}]

let result = use_global foo 1. 2.
[%%expect.type {|
val result : float
|}]

let result = use_global bar 1. 2.
[%%expect.error {|
Line 1, characters 24-27:
1 | let result = use_global bar 1. 2.
                            ^^^
Error: The value "bar" has type "float @ local -> float @ local -> unit"
       but an expression was expected of type "'a @ local -> ('b -> 'c)"
|}]
[%%expect.type {|
|}]

let use_portable_arg (f : (_ -> _) @ portable -> _) g = f g
let nonportable_arg (f @ nonportable) = f ()
let result = use_portable_arg nonportable_arg (fun () -> ())
[%%expect.type {|
val use_portable_arg :
  ('a : any) ('b : any) 'c.
    (('a -> 'b) @ portable -> 'c) -> ('a -> 'b) @ portable -> 'c
val nonportable_arg : (unit -> 'a) -> 'a
val result : unit
|}]

let use_nonportable_arg (f : (_ -> _) @ nonportable -> _) g = f g
let portable_arg (f @ portable) = f ()
let bad_use = use_nonportable_arg portable_arg (fun () -> ())
[%%expect.error {|
Line 3, characters 34-46:
3 | let bad_use = use_nonportable_arg portable_arg (fun () -> ())
                                      ^^^^^^^^^^^^
Error: The value "portable_arg" has type "(unit -> 'a) @ portable -> 'a"
       but an expression was expected of type "('b -> 'c) -> 'd"
|}]
[%%expect.type {|
val use_nonportable_arg :
  ('a : any) ('b : any) 'c. (('a -> 'b) -> 'c) -> ('a -> 'b) -> 'c
val portable_arg : (unit -> 'a) @ portable -> 'a
|}]

let use_uncontended_arg (f : _ @ uncontended -> _) x = f x
let contended_arg (x @ contended) = ()
let result = use_uncontended_arg contended_arg ()
[%%expect.type {|
val use_uncontended_arg : ('a -> 'b) -> 'a -> 'b
val contended_arg : 'a @ contended -> unit
val result : unit
|}]

let use_contended_arg (f : _ @ contended -> _) x = f x
let uncontended_arg (x @ uncontended) = ()
let bad_use = use_contended_arg uncontended_arg ()
[%%expect.error {|
Line 3, characters 32-47:
3 | let bad_use = use_contended_arg uncontended_arg ()
                                    ^^^^^^^^^^^^^^^
Error: The value "uncontended_arg" has type "'a -> unit"
       but an expression was expected of type "'b @ contended -> 'c"
|}]
[%%expect.type {|
val use_contended_arg : ('a @ contended -> 'b) -> 'a -> 'b
val uncontended_arg : 'a -> unit
|}]

let f : unit -> (unit -> string) @ local = fun () -> fun () -> "hello"
[%%expect.type {|
val f : unit -> (unit -> string) @ local
|}]

(* type error should preempt the mode error *)
let _ : string @ global = f ()
[%%expect.error {|
Line 1, characters 26-30:
1 | let _ : string @ global = f ()
                              ^^^^
Error: This expression has type "unit -> string"
       but an expression was expected of type "string"
       Hint: Did you forget to provide "()" as argument?
Hint: This function application is partial, maybe some arguments are missing.
|}]
[%%expect.type {|
|}]

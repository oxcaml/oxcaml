(* TEST
 flags = "-extension layout_poly_alpha -extension comprehensions";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let use_static (x @ static) = ()
[%%expect.type {|
val use_static : 'a @ static -> unit
|}]

let x @ static = 42
[%%expect.type {|
val x : int
|}]

let f (b @ dynamic) @ static =
    if b then "hello"
    else "world"
[%%expect.error {|
Lines 2-3, characters 4-16:
2 | ....if b then "hello"
3 |     else "world"
Error: The expression is "dynamic" because it has branches.
       However, the expression highlighted is expected to be "static".
|}]

let f (b @ static) @ static =
    if b then "hello"
    else "world"
[%%expect.error {|
Lines 2-3, characters 4-16:
2 | ....if b then "hello"
3 |     else "world"
Error: The expression is "dynamic" because it has branches.
       However, the expression highlighted is expected to be "static".
|}]

let f (b @ dynamic) @ dynamic =
    if b then "hello"
    else "world"
[%%expect.type {|
val f : bool -> string
|}]


(* CR-someday zqian: make it finer grained once slambda support static branching *)
let (f @ static) b =
    if b then "hello"
    else "world"
[%%expect.type {|
val f : bool -> string
|}]

(* Applications are always dynamic *)
(* CR-someday zqian: make it finer grained once slambda support generic static
   application. *)
let x @ static = f true
[%%expect.error {|
Line 1, characters 17-23:
1 | let x @ static = f true
                     ^^^^^^
Error: The expression is "dynamic"
         because function applications are always dynamic.
       However, the expression highlighted is expected to be "static".
|}]

(* Testing pattern match *)

(** Single branch is static, even if not exhaustive (staticity doesn't track
    exceptions) *)
let foo (b @ dynamic) @ static =
    match[@warning "-8"] b with
    | 42 -> "hello"
[%%expect.type {|
val foo : int -> string @ static
|}]

(** single branch is static, but the value matched stays at its mode *)
let foo (b @ dynamic) =
    match[@warning "-8"] b with
    | Some x -> use_static x
[%%expect.error {|
Line 3, characters 27-28:
3 |     | Some x -> use_static x
                               ^
Error: This value is "dynamic"
         because it is contained (via constructor "Some") in the value at line 3, characters 6-12
         which is "dynamic".
       However, the highlighted expression is expected to be "static".
|}]

(* refuted case is not counted *)
let foo (b @ dynamic) =
    match[@warning "-8"] b with
    | () -> "hello"
    | _ -> .
[%%expect.type {|
val foo : unit -> string
|}]

(* more than one branch - the result becomes dynamic. We don't support static
    branching, so the matched value being static doesn't help. *)
(* CR-someday zqian: make it finer grained once slambda support static branching *)
let foo (b @ static) @ static =
    match b with
    | true -> "hello"
    | false -> "hello"
[%%expect.error {|
Lines 2-4, characters 4-22:
2 | ....match b with
3 |     | true -> "hello"
4 |     | false -> "hello"
Error: The result of the cases is "dynamic" because it has branches.
       However, the result of the cases highlighted is expected to be "static".
|}]

(* Similiarly, the matched value becomes dynamic *)
let foo (b @ static) =
    match b with
    | Some x -> use_static x
    | None -> ()
[%%expect.error {|
Line 3, characters 27-28:
3 |     | Some x -> use_static x
                               ^
Error: This value is "dynamic"
         because it is contained (via constructor "Some") in the value at line 3, characters 6-12
         which is "dynamic" because it has branches.
       However, the highlighted expression is expected to be "static".
|}]

let foo (b @ dynamic) @ static =
    match[@warning "-8"] b with
    | 'a' .. 'z' -> "hello"
[%%expect.type {|
val foo : char -> string @ static
|}]

type t = Foo of bool

type u = Bar of bool | Baz of bool
[%%expect.type {|
type t = Foo of bool
type u = Bar of bool | Baz of bool
|}]

(* Or pattern is considered branching, because they introduces different bindings *)
let foo (b @ static) =
    match b with
    | (Bar x | Baz x) -> use_static x
[%%expect.error {|
Line 3, characters 36-37:
3 |     | (Bar x | Baz x) -> use_static x
                                        ^
Error: This value is "dynamic"
         because it is contained (via constructor "Baz") in the value at line 3, characters 15-20
         which is "dynamic" because it has branches.
       However, the highlighted expression is expected to be "static".
|}]

(* or pattern makes the bound value dynamic, but the branch can still return static *)
let foo (b @ static) @ static =
    match b with
    | (Bar x | Baz x) -> fun () -> x = true
[%%expect.type {|
val foo : u @ static -> (unit -> bool) @ static
|}]

let foo (b @ dynamic) @ static =
    match b with
    | true | false -> "hello"
[%%expect.type {|
val foo : bool -> string @ static
|}]

let foo (b @ dynamic) @ static =
    match[@warning "-8"] b with
    | Foo true -> "hello"
[%%expect.type {|
val foo : t -> string @ static
|}]

let foo (b @ dynamic) @ static =
    match b with
    | `Foo -> "hello"
[%%expect.type {|
val foo : [< `Foo ] -> string @ static
|}]

let foo (b @ dynamic) @ static =
    match[@warning "-8"] b with
    | [| |] -> "hello"
[%%expect.type {|
val foo : ('a : value_maybe_null). 'a array -> string @ static
|}]

(* Testing exceptions *)

(* mixing exception pattern and regular patterns are not good, even if [b] is static. *)
let foo (b @ static) @ static =
    match b with
    | x -> "hello"
    | exception _ -> "world"
[%%expect.error {|
Lines 2-4, characters 4-28:
2 | ....match b with
3 |     | x -> "hello"
4 |     | exception _ -> "world"
Error: The result of the cases is "dynamic" because it has branches.
       However, the result of the cases highlighted is expected to be "static".
|}]

let foo (b @ dynamic) @ static =
    match b with
    | b' -> "hello"
[%%expect.type {|
val foo : 'a -> string @ static
|}]

let foo (b @ dynamic) @ static =
    match b with
    | _ -> "hello"
[%%expect.type {|
val foo : 'a -> string @ static
|}]

let foo (b : unit @ dynamic) @ static =
    match b with
    | () -> "hello"
[%%expect.type {|
val foo : unit -> string @ static
|}]

let foo (b @ dynamic) @ static =
    match b with
    | (a, b) -> "hello"
[%%expect.type {|
val foo : 'a * 'b -> string @ static
|}]

(* CR-someday zqian: test dynamic modality once we care about the staticity
   of matched value. *)

(* TESTING patterns as function parameters *)
let foo : _ @ dynamic -> _ @ static = fun (Foo _) -> "hello"
[%%expect.type {|
val foo : t -> string @ static
|}]

let foo : _ @ dynamic -> _ @ static = fun (Foo x) -> x
[%%expect.error {|
Line 1, characters 53-54:
1 | let foo : _ @ dynamic -> _ @ static = fun (Foo x) -> x
                                                         ^
Error: This value is "dynamic"
         because it is contained (via constructor "Foo") in the value at line 1, characters 42-49
         which is "dynamic".
       However, the highlighted expression is expected to be "static".
|}]

let foo : _ @ static -> _ @ static = fun (Bar x | Baz x ) -> x
[%%expect.error {|
Line 1, characters 61-62:
1 | let foo : _ @ static -> _ @ static = fun (Bar x | Baz x ) -> x
                                                                 ^
Error: This value is "dynamic"
         because it is contained (via constructor "Baz") in the value at line 1, characters 50-55
         which is "dynamic" because it has branches.
       However, the highlighted expression is expected to be "static".
|}]

let foo : _ @ dynamic -> _ @ static = fun (Bar x | Baz x ) -> "hello"
[%%expect.type {|
val foo : u -> string @ static
|}]

let foo : _ @ dynamic -> _ @ static = fun (Foo x) -> "hello"
[%%expect.type {|
val foo : t -> string @ static
|}]

let[@warning "-8"] foo : _ @ dynamic -> _ @ static = function
    | Foo true -> "hello"
[%%expect.type {|
val foo : t -> string @ static
|}]

let foo : _ @ dynamic -> _ @ static = function
    | Foo x -> "hello"
[%%expect.type {|
val foo : t -> string @ static
|}]

let foo : _ @ dynamic -> _ @ static = function
    | Bar x | Baz x -> x
[%%expect.error {|
Line 2, characters 23-24:
2 |     | Bar x | Baz x -> x
                           ^
Error: This value is "dynamic"
         because it is contained (via constructor "Baz") in the value at line 2, characters 14-19
         which is "dynamic".
       However, the highlighted expression is expected to be "static".
|}]

(* TESTING let *)

let foo (b : t @ dynamic) @ static =
    let[@warning "-8"] (Foo true) = b in
    "hello"
[%%expect.type {|
val foo : t -> string @ static
|}]


let foo (b : t @ dynamic) @ static =
    let[@warning "-8"] (Foo _x) = b in
    "hello"
[%%expect.type {|
val foo : t -> string @ static
|}]


let foo (b  @ dynamic) @ static =
    let (Bar _x | Baz _x) = b in
    "hello"
[%%expect.type {|
val foo : u -> string @ static
|}]

let foo (b  @ static) =
    let (Bar x | Baz x) = b in
    use_static x
[%%expect.error {|
Line 3, characters 15-16:
3 |     use_static x
                   ^
Error: This value is "dynamic"
         because it is contained (via constructor "Baz") in the value at line 2, characters 17-22
         which is "dynamic" because it has branches.
       However, the highlighted expression is expected to be "static".
|}]

let foo (b : t @ dynamic) @ static =
    try b with e -> Foo true
[%%expect.error {|
Line 2, characters 4-28:
2 |     try b with e -> Foo true
        ^^^^^^^^^^^^^^^^^^^^^^^^
Error: The expression is "dynamic" because try-with clauses are always dynamic.
       However, the expression highlighted is expected to be "static".
|}]

let foo (b : t @ static) @ static =
    try b with e -> Foo true
[%%expect.error {|
Line 2, characters 4-28:
2 |     try b with e -> Foo true
        ^^^^^^^^^^^^^^^^^^^^^^^^
Error: The expression is "dynamic" because try-with clauses are always dynamic.
       However, the expression highlighted is expected to be "static".
|}]

let foo (b : t @ static) @ dynamic =
    try b with e -> Foo true
[%%expect.type {|
val foo : t @ static -> t
|}]

let foo (b : t @ dynamic) @ static =
    let (Foo x) = b in
    "hello"
[%%expect.type {|
val foo : t -> string @ static
|}]

(* TESTING modules *)

(* structure can always be defined to be static, even if containing dynamic things *)
module (M @ static) = struct
    let x = Random.bool ()
end
[%%expect.type {|
module M : sig val x : bool @@ dynamic end
|}]

let x = Random.bool ()

(* functor can always be defined to be static, even if close over dynamic things *)
module (F @ static) (M : sig end @ static) = struct
    let x = x
end
[%%expect.type {|
val x : bool
module F : functor (M : sig end @ static) -> sig val x : bool end
|}]

module (M @ static) = struct
    let (Foo x) = Foo (Random.bool ())
end
[%%expect.type {|
module M : sig val x : bool @@ dynamic end
|}]

(* or pattern makes [x] dynamic, even though the RHS is static. *)
module (M @ static) = struct
    let (Bar x | Baz x) @ static = Bar true
end
[%%expect.type {|
module M : sig val x : bool @@ dynamic end
|}]

module (M @ static) = struct
    let[@warning "-8"] (Baz x) = Bar false

    let () = use_static x
end
[%%expect.type {|
module M : sig val x : bool end
|}]

module (M @ static) : sig
    class point : object
        val mutable x : int
    end
end = struct
    class point = object
        val mutable x = 0
    end
end
[%%expect.type {|
module M : sig class point : object val mutable x : int end end
|}]

(* Staticity interacts with functors as follows:
   - Functors with a parameter annotated as [static] are template functors,
     otherwise they are non-template functors.
   - Non-template functors are dynamic.
   - Results of non-template functor applications are dynamic.
   - Applied template functors must be static. *)

(* A static functor takes a static parameter. *)
module (F @ static) (X : sig end @ static) = struct end
[%%expect.type {|
module F : functor (X : sig end @ static) -> sig end
|}]

(* Static functor, dynamic (unannotated) parameter: a contradiction. *)
module (F @ static) (X : sig end) = struct end
[%%expect.error {|
Line 1, characters 20-46:
1 | module (F @ static) (X : sig end) = struct end
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The module is "dynamic"
         because non-template functors are always dynamic.
       However, the module highlighted is expected to be "static".
|}]

(* Likewise with an explicitly dynamic parameter. *)
module (F @ static) (X : sig end @ dynamic) = struct end
[%%expect.error {|
Line 1, characters 20-56:
1 | module (F @ static) (X : sig end @ dynamic) = struct end
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The module is "dynamic"
         because non-template functors are always dynamic.
       However, the module highlighted is expected to be "static".
|}]

(* [F] is defined as [static] (due to the parameter) and weakened to [dynamic]. *)
module (F @ dynamic) (X : sig end @ static) = struct end
[%%expect.type {|
module F : functor (X : sig end @ static) -> sig end
|}]

(* Generative functors are always dynamic. *)
module (F @ static) () = struct end
[%%expect.error {|
Line 1, characters 20-35:
1 | module (F @ static) () = struct end
                        ^^^^^^^^^^^^^^^
Error: The module is "dynamic" because generative functors are always dynamic.
       However, the module highlighted is expected to be "static".
|}]

(* ...and so are their applications. *)
module M = struct
  module F () = struct let x = 1 end
  module Y = F ()
  let _ @ static = Y.x
end
[%%expect.error {|
Line 4, characters 19-22:
4 |   let _ @ static = Y.x
                       ^^^
Error: This value is "dynamic"
         because generative functor applications are always dynamic.
       However, the highlighted expression is expected to be "static".
|}]

(* A non-template functor can only ever return [@ dynamic]. *)
module F : functor (X : sig end) -> sig end @ static =
  functor (X : sig end) -> struct end
[%%expect.error {|
Line 1, characters 19-43:
1 | module F : functor (X : sig end) -> sig end @ static =
                       ^^^^^^^^^^^^^^^^^^^^^^^^
Error: The functor return is "dynamic"
         because non-template functor applications are always dynamic.
       However, the functor return highlighted is expected to be "static".
|}]

module F : functor (X : sig end) -> sig val x : int end @ static =
  functor (X : sig end) -> struct let x = 42 end
[%%expect.error {|
Line 1, characters 19-55:
1 | module F : functor (X : sig end) -> sig val x : int end @ static =
                       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The functor return is "dynamic"
         because non-template functor applications are always dynamic.
       However, the functor return highlighted is expected to be "static".
|}]

(* ...and a static functor returning a dynamic result. *)
module F : functor (X : sig end @ static) -> sig end @ dynamic =
  functor (X : sig end @ static) -> struct end
[%%expect.type {|
module F : functor (X : sig end @ static) -> sig end
|}]

(* The following fails: F's return mode is inferred, but zapped to legacy (dynamic)
   due to being at top-level. *)
module (F @ static) (X : sig end @ static) = struct end
module (Y @ static) = F(struct end)
[%%expect.error {|
Line 2, characters 22-35:
2 | module (Y @ static) = F(struct end)
                          ^^^^^^^^^^^^^
Error: The module is "dynamic" but is expected to be "static".
|}]
[%%expect.type {|
module F : functor (X : sig end @ static) -> sig end
|}]

(* The same binding inside a structure succeeds (no longer zapped by top-level) *)
module M = struct
  module F (X : sig end @ static) = struct end
  module (Y @ static) = F(struct end)
end
[%%expect.type {|
module M :
  sig
    module F : functor (X : sig end @ static) -> sig end @ static
    module Y : sig end
  end
|}]

(* Dually, a dynamic functor cannot return at static. *)
module M = struct
  module F (X : sig end) = struct end
  module (Y @ static) = F(struct end)
end
[%%expect.error {|
Line 3, characters 24-37:
3 |   module (Y @ static) = F(struct end)
                            ^^^^^^^^^^^^^
Error: The module is "dynamic"
         because non-template functor applications are always dynamic.
       However, the module highlighted is expected to be "static".
|}]

(* Template functor that captures a dynamic value. *)
module (M @ static) = struct
  let y = 2 + 2
  module F (X : sig end @ static) = struct let () = ignore y end
  module (Y @ static) = F(struct end)
end
[%%expect.type {|
module M :
  sig
    val y : int @@ dynamic
    module F : functor (X : sig end @ static) -> sig end @ static
    module Y : sig end
  end
|}]

(* At top level, the outer functor's return - the intermediate functor - is
   inferred but zapped to dynamic. *)
module (F @ static) (A : sig end @ static) (B : sig end @ static) = struct end
module (Y @ static) = F(struct end)(struct end)
[%%expect.error {|
Line 2, characters 22-35:
2 | module (Y @ static) = F(struct end)(struct end)
                          ^^^^^^^^^^^^^
Error: The functor is "dynamic"
       but is expected to be "static"
         because it is a template functor instantiated here.
|}]
[%%expect.type {|
module F : functor (A : sig end @ static) (B : sig end @ static) -> sig end
|}]

(* The same definition inside a structure works fine. *)
module M = struct
  module F (A : sig end @ static) (B : sig end @ static) = struct end
  module (Y @ static) = F(struct end)(struct end)
end
[%%expect.type {|
module M :
  sig
    module F :
      functor (A : sig end @ static) ->
        (functor (B : sig end @ static) -> sig end @ static) @ static
    module Y : sig end
  end
|}]

(* A non-template functor cannot be coerced to a template functor *)
module F : functor (X : sig end @ static) -> sig end =
  functor (X : sig end) -> struct end
[%%expect.error {|
Line 2, characters 10-37:
2 |   functor (X : sig end) -> struct end
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         functor (X : sig end) -> sig end
       is not included in
         functor (X : sig end @ static) -> sig end
       Their staticities disagree: one is a template functor
       and the other is not.
|}]

(* The items bound by [include functor] follow the same rules
   as the result of a functor application. *)
module M = struct
  module F (X : sig end) @ static = struct let x = 1 end
  module Y = struct include functor F end
  let _ @ static = Y.x
end
[%%expect.error {|
Line 4, characters 19-22:
4 |   let _ @ static = Y.x
                       ^^^
Error: This value is "dynamic"
         because non-template functor applications are always dynamic.
       However, the highlighted expression is expected to be "static".
|}]

module M = struct
  module F (X : sig end @ static) = struct let x = 1 end
  module Y = struct include functor F end
  let _ @ static = Y.x
end
[%%expect.type {|
module M :
  sig
    module F : functor (X : sig end @ static) -> sig val x : int end @ static
    module Y : sig val x : int end
  end
|}]

(* [include functor] in signatures *)
module M = struct
  module type F = functor (_ : sig end) -> sig val x : int end
  module type T = sig
    module Y : sig include functor F end
  end
end
[%%expect.type {|
module M :
  sig
    module type F = sig end -> sig val x : int end
    module type T = sig module Y : sig val x : int end end
  end
|}]

module M = struct
  module type F = functor (_ : sig end @ static) -> sig val x : int end
  module type T = sig
    module Y : sig include functor F end
  end
end
[%%expect.type {|
module M :
  sig
    module type F = sig end @ static -> sig val x : int end
    module type T = sig module Y : sig val x : int end end
  end
|}]

(* with an explicit [@@ dynamic] *)
module M = struct
  module type F = functor (_ : sig end @ static) -> sig val x : int end
  module type T = sig
    module Y : sig @@ dynamic include functor F end
  end
end
[%%expect.type {|
module M :
  sig
    module type F = sig end @ static -> sig val x : int end
    module type T = sig module Y : sig val x : int @@ dynamic end end
  end
|}]

(* with an explicit [@@ dynamic] on [include functor] *)
module M = struct
  module type F = functor (_ : sig end @ static) -> sig val x : int end
  module type T = sig
    module Y : sig val y : int include functor F @@ dynamic end
  end
end
[%%expect.type {|
module M :
  sig
    module type F = sig end @ static -> sig val x : int end
    module type T =
      sig module Y : sig val y : int val x : int @@ dynamic end end
  end
|}]

(* non-empty argument to [include functor] *)
(* CR jbachurski: fix -- [x] can be static here *)
module M = struct
  module type F =
    functor (_ : sig val x : int end @ static) -> sig val x : int end
  module type T = sig
    module Y : sig val x : int include functor F end
  end
end
[%%expect.error {|
Line 5, characters 47-48:
5 |     module Y : sig val x : int include functor F end
                                                   ^
Error: Signature mismatch in included functor's parameter:
       Values do not match:
         val x : int (* in a structure at dynamic *)
       is not included in
         val x : int (* in a structure at static *)
       The first is "dynamic"
       but the second is "static".
|}]

(* non-empty argument to [include functor] available with [@@ dynamic] *)
(* CR jbachurski: fix -- [x] can be static here *)
module M = struct
  module type F =
    functor (_ : sig val x : int end @ static) -> sig val x : int end
  module type T = sig
    module Y : sig val x : int @@ dynamic include functor F end
  end
end
[%%expect.error {|
Line 5, characters 58-59:
5 |     module Y : sig val x : int @@ dynamic include functor F end
                                                              ^
Error: Signature mismatch in included functor's parameter:
       Values do not match:
         val x : int @@ dynamic (* in a structure at dynamic *)
       is not included in
         val x : int (* in a structure at static *)
       The first is "dynamic"
       but the second is "static".
|}]

(* the entire module is under [@@ dynamic] *)
module M = struct
  module type F =
    functor (_ : sig val x : int end @ static) -> sig val x : int end
  module type T = sig
    module Y : sig @@ dynamic val x : int include functor F end
  end
end
[%%expect.error {|
Line 5, characters 58-59:
5 |     module Y : sig @@ dynamic val x : int include functor F end
                                                              ^
Error: Signature mismatch in included functor's parameter:
       Values do not match:
         val x : int @@ dynamic (* in a structure at dynamic *)
       is not included in
         val x : int (* in a structure at static *)
       The first is "dynamic"
       but the second is "static".
|}]

(* a class in the argument to [include functor] *)
module M = struct
  module type F =
    functor (_ : sig class c : object end end @ static) -> sig val y : int end
  module type T = sig
    module Y : sig class c : object end include functor F end
  end
end
[%%expect.type {|
module M :
  sig
    module type F =
      sig class c : object  end end @ static -> sig val y : int end
    module type T =
      sig module Y : sig class c : object  end val y : int end end
  end
|}]

(* likewise in a structure *)
module M = struct
  module F (X : sig class c : object end end @ static) = struct let y = 1 end
  module Y = struct class c = object end include functor F end
end
[%%expect.type {|
module M :
  sig
    module F :
      functor (X : sig class c : object  end end @ static) ->
        sig val y : int end
    module Y : sig class c : object  end val y : int end
  end
|}]

module type Id = sig val poly_ id : 'a -> 'a end
[%%expect.type {|
module type Id = sig val poly_ id : 'a -> 'a end
|}]

(* template and non-template functors cannot be coerced either way *)
module F (M : sig
  module Make : functor (_ : Id @ static) -> Id @ static
end) : sig
  module Make : functor (_ : Id) -> Id
end = M
[%%expect.error {|
Line 5, characters 6-7:
5 | end = M
          ^
Error: Signature mismatch:
       Modules do not match:
         sig
           module Make :
             functor (Arg : Id @ static) ->
               sig val poly_ id : 'a -> 'a end @ static
         end
       is not included in
         sig module Make : Id -> Id end
       In module "Make":
       Modules do not match:
         functor (Arg : Id @ static) ->
           sig val poly_ id : 'a -> 'a end @ static
       is not included in
         Id -> Id
       In module "Make":
       Their staticities disagree: one is a template functor
       and the other is not.
|}]

module F (M : sig
  module Make : functor (_ : Id) -> Id
end) : sig
  module Make : functor (_ : Id @ static) -> Id @ static
end = M
[%%expect.error {|
Line 5, characters 6-7:
5 | end = M
          ^
Error: Signature mismatch:
       Modules do not match:
         sig
           module Make :
             functor (Arg : Id) -> sig val poly_ id : 'a -> 'a end
         end
       is not included in
         sig module Make : Id @ static -> Id @ static end
       In module "Make":
       Modules do not match:
         functor (Arg : Id) -> sig val poly_ id : 'a -> 'a end
       is not included in
         Id @ static -> Id @ static
       In module "Make":
       Their staticities disagree: one is a template functor
       and the other is not.
|}]

(* inconsistent template functor types *)
module F (M : sig
  module Make : functor (_ : Id) -> Id @ static
end) : sig
  module Make : functor (_ : Id) -> Id
end = M
[%%expect.error {|
Line 2, characters 24-38:
2 |   module Make : functor (_ : Id) -> Id @ static
                            ^^^^^^^^^^^^^^
Error: The functor return is "dynamic"
         because non-template functor applications are always dynamic.
       However, the functor return highlighted is expected to be "static".
|}]

module F (M : sig
  module Make : functor (_ : Id) -> Id
end) : sig
  module Make : functor (_ : Id @ static) -> Id
end = M
[%%expect.error {|
Line 5, characters 6-7:
5 | end = M
          ^
Error: Signature mismatch:
       Modules do not match:
         sig
           module Make :
             functor (Arg : Id) -> sig val poly_ id : 'a -> 'a end
         end
       is not included in
         sig module Make : Id @ static -> Id end
       In module "Make":
       Modules do not match:
         functor (Arg : Id) -> sig val poly_ id : 'a -> 'a end
       is not included in
         Id @ static -> Id
       In module "Make":
       Their staticities disagree: one is a template functor
       and the other is not.
|}]

(* persistent modules are currently dynamic. *)
(* CR-soon zqian: remove this restriction *)
module (L @ static) = List
[%%expect.error {|
Line 1, characters 22-26:
1 | module (L @ static) = List
                          ^^^^
Error: The module is "dynamic" but is expected to be "static".
|}]

(* primitives are always static, unless you override *)
external reraise : exn -> 'a @@ portable = "%reraise"
let _ @ static = reraise
[%%expect.type {|
external reraise : exn -> 'a = "%reraise"
- : exn -> 'a
|}]

external reraise : exn -> 'a @@ portable dynamic = "%reraise"
let _ @ static = reraise
[%%expect.error {|
Line 2, characters 17-24:
2 | let _ @ static = reraise
                     ^^^^^^^
Error: This value is "dynamic" but is expected to be "static".
|}]
[%%expect.type {|
external reraise : exn -> 'a = "%reraise"
|}]

(* This is a regression test for a bug that constrained
   static to dynamic under a constant lock (e.g. in a for-loop) *)
let f (x @ static) =
  for _i = 0 to 0 do
    let _ @ static = x in
    ()
  done
[%%expect.type {|
val f : 'a @ static -> unit
|}]

let f (x @ dynamic) =
  for _i = 0 to 0 do
    let _ @ static = x in
    ()
  done
[%%expect.error {|
Line 3, characters 21-22:
3 |     let _ @ static = x in
                         ^
Error: This value is "dynamic" but is expected to be "static".
|}]

(* For-loop indices are dynamic *)
let f n =
  for i = 0 to n do
    let _ @ static = i in ()
  done
[%%expect.error {|
Line 3, characters 21-22:
3 |     let _ @ static = i in ()
                         ^
Error: This value is "dynamic" but is expected to be "static".
|}]

(* Comprehension indices are dynamic *)
let f n = [ (i @ static) for i = 0 to n ]
[%%expect.error {|
Line 1, characters 13-14:
1 | let f n = [ (i @ static) for i = 0 to n ]
                 ^
Error: The value "i" has type "int" but an expression was expected of type
         "'a list"
|}]

(* Unpacked first class modules must be dynamic *)
module type S = sig val y : int end
let unpack_static (p : (module S)) =
  let module F (X : S @ static) = struct
    let z = X.y + 1
  end in
  let module M @ static = (val p) in
  ()
[%%expect.error {|
Line 6, characters 26-33:
6 |   let module M @ static = (val p) in
                              ^^^^^^^
Error: The module is "dynamic"
         because unpacked first-class modules are always dynamic.
       However, the module highlighted is expected to be "static".
|}]
[%%expect.type {|
module type S = sig val y : int end
|}]

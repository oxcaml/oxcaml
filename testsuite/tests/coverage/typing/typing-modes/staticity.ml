(* TEST
 flags = "-extension layout_poly_alpha -extension comprehensions";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-modes/staticity.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Applications are always dynamic *)
(* CR-someday zqian: make it finer grained once slambda support generic static
   application. *)
let x @ static = f true
[%%expect.error {|
File "_", line 1, characters 17-23:
Error: The expression is dynamic
         because function applications are always dynamic.
       However, the expression highlighted is expected to be static.
|}]

(* more than one branch - the result becomes dynamic. We don't support static
    branching, so the matched value being static doesn't help. *)
(* CR-someday zqian: make it finer grained once slambda support static branching *)
let foo (b @ static) @ static =
    match b with
    | true -> "hello"
    | false -> "hello"
[%%expect.error {|
File "_", lines 1-3, characters 4-22:
Error: The result of the cases is dynamic because it has branches.
       However, the result of the cases highlighted is expected to be static.
|}]

let foo (b @ dynamic) @ static =
    match[@warning "-8"] b with
    | 'a' .. 'z' -> "hello"
[%%expect.type {|
val foo : char -> string @ static
|}]

type t = Foo of bool
[%%expect.type {|
type t = Foo of bool
|}]

type u = Bar of bool | Baz of bool
[%%expect.type {|
type u = Bar of bool | Baz of bool
|}]

let foo (b : t @ dynamic) @ static =
    try b with e -> Foo true
[%%expect.error {|
File "_", line 1, characters 4-28:
Error: The expression is dynamic because try-with clauses are always dynamic.
       However, the expression highlighted is expected to be static.
|}]

(* Static functor, dynamic (unannotated) parameter: a contradiction. *)
module (F @ static) (X : sig end) = struct end
[%%expect.error {|
File "_", line 1, characters 20-46:
Error: The module is dynamic
         because non-template functors are always dynamic.
       However, the module highlighted is expected to be static.
|}]

(* Generative functors are always dynamic. *)
module (F @ static) () = struct end
[%%expect.error {|
File "_", line 1, characters 20-35:
Error: The module is dynamic because generative functors are always dynamic.
       However, the module highlighted is expected to be static.
|}]

(* ...and so are their applications. *)
module M = struct
  module F () = struct let x = 1 end
  module Y = F ()
  let _ @ static = Y.x
end
[%%expect.error {|
File "_", line 3, characters 19-22:
Error: This value is dynamic
         because generative functor applications are always dynamic.
       However, the highlighted expression is expected to be static.
|}]

(* A non-template functor can only ever return [@ dynamic]. *)
module F : functor (X : sig end) -> sig end @ static =
  functor (X : sig end) -> struct end
[%%expect.error {|
File "_", line 1, characters 19-43:
Error: The functor return is dynamic
         because non-template functor applications are always dynamic.
       However, the functor return highlighted is expected to be static.
|}]

(* A non-template functor cannot be coerced to a template functor *)
module F : functor (X : sig end @ static) -> sig end =
  functor (X : sig end) -> struct end
[%%expect.error {|
File "_", line 1, characters 10-37:
Error: Signature mismatch:
       Modules do not match:
         functor (X : sig end) -> sig end
       is not included in
         functor (X : sig end @ static) -> sig end
       Their staticities disagree: one is a template functor
       and the other is not.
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
File "_", line 4, characters 47-48:
Error: Signature mismatch in included functor's parameter:
       Values do not match:
         val x : int (* in a structure at dynamic *)
       is not included in
         val x : int (* in a structure at static *)
       The first is dynamic
       but the second is static.
       File "<phrase_12>", line 2, characters 21-32: Expected declaration
       File "<phrase_12>", line 4, characters 19-30: Actual declaration
|}]

(* Unpacked first class modules must be dynamic *)
module type S = sig val y : int end
[%%expect.type {|
module type S = sig val y : int end
|}]
let unpack_static (p : (module S)) =
  let module F (X : S @ static) = struct
    let z = X.y + 1
  end in
  let module M @ static = (val p) in
  ()
[%%expect.error {|
File "_", line 4, characters 26-33:
Error: The module is dynamic
         because unpacked first-class modules are always dynamic.
       However, the module highlighted is expected to be static.
|}]

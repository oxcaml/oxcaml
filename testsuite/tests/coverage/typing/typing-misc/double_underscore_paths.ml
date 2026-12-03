(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/double_underscore_paths.ml, an expect test. *)

(* A path through a module [A__B] is printed through [A.B] when [A.B] is an
   alias of [A__B], as in libraries packed with dune. *)
module Foo__Bar = struct type t = A end
[%%expect.type {|
module Foo__Bar : sig type t = A end
|}]
module Foo = struct module Bar = Foo__Bar end
[%%expect.type {|
module Foo : sig module Bar = Foo__Bar end
|}]
let x = Foo__Bar.A
[%%expect.type {|
val x : Foo.Bar.t
|}]
let _ = (x : int)
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The value x has type Foo.Bar.t but an expression was expected of type
         int
|}]


(* Not when [A.B] is another module. *)
module Baz__Qux = struct type t = B end
[%%expect.type {|
module Baz__Qux : sig type t = B end
|}]
module Baz = struct module Qux = struct type t = C end end
[%%expect.type {|
module Baz : sig module Qux : sig type t = C end end
|}]
let y = Baz__Qux.B
[%%expect.type {|
val y : Baz__Qux.t
|}]
let _ = (y : int)
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The value y has type Baz__Qux.t but an expression was expected of type
         int
|}]



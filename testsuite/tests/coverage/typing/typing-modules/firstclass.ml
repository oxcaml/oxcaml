(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/firstclass.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type S = sig type u type t end
[%%expect.type {|
module type S = sig type u type t end
|}]
module type S' = sig type t = int type u = bool end
[%%expect.type {|
module type S' = sig type t = int type u = bool end
|}]

(* ok to convert between structurally equal signatures, and parameters
   are inferred *)
let f (x : (module S with type t = 'a and type u = 'b)) = (x : (module S'))
[%%expect.type {|
val f : (module S with type t = int and type u = bool) -> (module S')
|}]
let g x = (x : (module S with type t = 'a and type u = 'b) :> (module S'))
[%%expect.type {|
val g : (module S with type t = int and type u = bool) -> (module S')
|}]
;;

module type Prim_Id = sig external id: 'a -> 'a = "%identity" end
[%%expect.type {|
module type Prim_Id = sig external id : 'a -> 'a = "%identity" end
|}]
module type Id = sig val id: 'a -> 'a end
[%%expect.type {|
module type Id = sig val id : 'a -> 'a end
|}]
module Named = struct end
[%%expect.type {|
module Named : sig end
|}]
module type Alias = sig module Alias = Named end
[%%expect.type {|
module type Alias = sig module Alias = Named end
|}]
module type Nested = sig module Alias: sig end end
[%%expect.type {|
module type Nested = sig module Alias : sig end end
|}]

let coerce_alias x = (x:(module Alias):>(module Nested))
[%%expect.error {|
File "_", line 1, characters 21-56:
Error: Type (module Alias) is not a subtype of (module Nested)
       The two first-class module types differ by a coercion of
       a module alias Named to a module.
|}]

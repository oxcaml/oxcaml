(* TEST
 flags = "-extension layouts_alpha -extension layout_poly_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Any in modules: we support signatures whose values have types with
   unrepresentable layouts. We enforce representability when modules are
   constructed or accessed. *)

module type S = sig
  type t : any
  val x : t
  val y : int
end
[%%expect.type {|
|}]

(* We can't project out of a module without knowing its representation. *)
module M : S = struct
  type t = int
  let x = 42
  let y = 43
end

let y = M.y
[%%expect.type {|
|}]

let f (module M : S) = M.y
[%%expect.type {|
|}]

(* We can project out of the module if we know [t]'s layout. *)
let f (type a : value) (module M : S with type t = a) = M.y
[%%expect.type {|
|}]

(* The same rules apply for projecting out submodules, exceptions, and classes. *)
module type Inner = sig
  val y : int
  val z : int
end

module type S2 = sig
  type t : any
  val x : t
  module N : Inner
  exception Failure
  class foo : unit -> object
      method bar : unit
  end
end
[%%expect.type {|
|}]

let f (module M : S2) = (module M.N : Inner)
[%%expect.type {|
|}]

let f (type a : value) (module M : S2 with type t = a) = (module M.N : Inner)
[%%expect.type {|
|}]

let f (module M : S2) = raise M.Failure
[%%expect.type {|
|}]

let f (type a : value) (module M : S2 with type t = a) = raise M.Failure
[%%expect.type {|
|}]

let f (module M : S2) = new M.foo
[%%expect.type {|
|}]

let f (type a : value) (module M : S2 with type t = a) = new M.foo
[%%expect.type {|
|}]

(* Same rules apply to submodules of functor arguments. *)
module F (M : S2) = struct module A = M.N end
[%%expect.type {|
|}]

module type Value_witness = sig
  type t : value
end
[%%expect.type {|
|}]

module F (V : Value_witness) (M : S2 with type t = V.t) = struct module A = M.N end
[%%expect.type {|
|}]

(* Paths that only mention types or module types don't project anything at
   runtime, so they don't require the module to be representable. *)
module type Inner_with_type = sig
  type u
  val z : int
end

module type S3 = sig
  type t : any
  val x : t
  module N : Inner_with_type
end

module F (M : S3) = struct
  type u = M.N.u
  module type T = module type of M.N
end
[%%expect.type {|
|}]

(* Like projections from unrepresentable modules, addresses inside functor
   applications can't be computed. Accessing types through them mustn't
   force one. *)
module G (X : sig end) = struct
  module N = struct type u = int end
end
module Empty = struct end
type u = G(Empty).N.u
[%%expect.type {|
|}]

(* Addresses of non-primitive externals need to record a compilation unit,
   but that shouldn't force the address. *)
module type S4 = sig
  type t : any
  val x : t

  module N : sig
    external getenv : string -> string = "caml_sys_getenv"
  end
end
[%%expect.type {|
|}]

module F (M : S4) = struct
  let home = M.N.getenv "HOME"
end
[%%expect.type {|
|}]

(* Can include in signatures without knowing the module representation. *)
module type Including_S = sig
  include S
end
[%%expect.type {|
|}]

(* But we need to know the module representation to include in structures. *)
module F(M : S) = struct
  include M
end
[%%expect.error {|
Line 2, characters 2-11:
2 |   include M
      ^^^^^^^^^
Error: This module contains unrepresentable items, so it cannot be included.
Line 3, characters 2-11:
3 |   val x : t
      ^^^^^^^^^
  "x" is not representable.
  The layout of t is any
    because of the definition of t at line 2, characters 2-14.
  But the layout of t must be representable
    because it's the type of an item in a module being included.
|}]
[%%expect.type {|
|}]

module F
    (V : Value_witness)
    (M : S with type t = V.t) = struct
  include M
end
[%%expect.type {|
|}]

(* Regression test: templates can close over included values that were originally
   unrepresentable. *)

module F (V : Value_witness) (M : S with type t = V.t) = struct
  include M
  let poly_ g y = (x, y)
end
[%%expect.type {|
|}]

module F (V : Value_witness) (M : S with type t = V.t) = struct
  include M
  module G (X : sig end @ static) = struct let y = x end
end
[%%expect.type {|
|}]

(* Same for [open]ed values. *)

module F (V : Value_witness) (M : S with type t = V.t) = struct
  open M
  let poly_ g y = (x, y)
end
[%%expect.type {|
|}]

module F (V : Value_witness) (M : S with type t = V.t) = struct
  open M
  module G (X : sig end @ static) = struct let y = x end
end
[%%expect.type {|
|}]

(* [open]ing a module expression binds its items like an [include] does *)
module F (V : Value_witness) (M : S with type t = V.t) = struct
  open (M : S with type t = V.t)
  let poly_ g y = (x, y)
end
[%%expect.type {|
|}]

module F (V : Value_witness) (M : S with type t = V.t) = struct
  open (M : S with type t = V.t)
  module G (X : sig end @ static) = struct let y = x end
end
[%%expect.type {|
|}]

(* In general, we can't open a module without knowing its representation. *)

module F (M : S) = struct
  (* This is permitted because its addresses gets resolved lazily *)
  open M
end
[%%expect.type {|
|}]

module F (M : S) = struct
  open M
  (* ...but this isn't, because it gets compiled as the projection [M.y]. *)
  let y = y
end
[%%expect.type {|
|}]

module F (M : S) = struct
  open (M : S)
end
[%%expect.error {|
Line 2, characters 2-14:
2 |   open (M : S)
      ^^^^^^^^^^^^
Error: This module contains unrepresentable items, so it cannot be opened.
Line 3, characters 2-11:
3 |   val x : t
      ^^^^^^^^^
  "x" is not representable.
  The layout of t is any
    because of the definition of t at line 2, characters 2-14.
  But the layout of t must be representable
    because it's the type of an item in a module being opened.
|}]
[%%expect.type {|
|}]

module F (V : Value_witness) (M : S with type t = V.t) = struct
  open (M : S with type t = V.t)
end
[%%expect.type {|
|}]

let f (m : (module S)) =
  let open (val m) in
  ()
[%%expect.error {|
Line 2, characters 6-18:
2 |   let open (val m) in
          ^^^^^^^^^^^^
Error: This module contains unrepresentable items, so it cannot be opened.
Line 3, characters 2-11:
3 |   val x : t
      ^^^^^^^^^
  "x" is not representable.
  The layout of t is any
    because of the definition of t at line 2, characters 2-14.
  But the layout of t must be representable
    because it's the type of an item in a module being opened.
|}]
[%%expect.type {|
|}]

let f (type a : value) (m : (module S with type t = a)) =
  let open (val m) in
  ()
[%%expect.type {|
|}]

module G (X : sig end) : S = struct
  type t = int
  let x = 1
  let y = 2
end
[%%expect.type {|
|}]

module F (X : sig end) = struct
  open G(X)
end
[%%expect.error {|
Line 2, characters 2-11:
2 |   open G(X)
      ^^^^^^^^^
Error: This module contains unrepresentable items, so it cannot be opened.
Line 3, characters 2-11:
3 |   val x : t
      ^^^^^^^^^
  "x" is not representable.
  The layout of t is any
    because of the definition of t at line 2, characters 2-14.
  But the layout of t must be representable
    because it's the type of an item in a module being opened.
|}]
[%%expect.type {|
|}]

(* Opens in signatures only take paths and bind nothing at runtime, so they
   don't require the module to be representable. *)
module type U = sig
  module M : S
  open M
  val z : t
end
[%%expect.type {|
|}]

(* Signature inclusion checks with t at different layouts *)
module Sig_ok : S = struct
  type t = int
  let x = 1
  let y = 2
end
[%%expect.type {|
|}]

module Sig_ok2 : S = struct
  type t = float#
  let x = #42.5
  let y = 2
end
[%%expect.type {|
|}]

(* Signature inclusion with nontrivial coercions *)
module Sig_extra : S = struct
  type t = int
  let x = 1
  let y = 2
  let z = 3 (* This gets dropped *)
end
[%%expect.type {|
|}]

module Sig_reorder : S = struct
  type t = int
  let y = 2 (* These get reordered *)
  let x = 1
end
[%%expect.type {|
|}]

(* Signature inclusion *)

module type U = sig
  val y : int
end

module G (X : U) = struct type u = int end
[%%expect.type {|
|}]

(* CR-soon jkerrigan: The only reason this is rejected is because we check
   signature inclusion by building a coercion. Fix this by introducing a
   separate check that doesn't build one. *)
module F (M : S) = struct
  (* [G(M).u] checks [S <: U] at the type level. *)
  type v = G(M).u
end
[%%expect.error {|
Line 3, characters 11-15:
3 |   type v = G(M).u
               ^^^^
Error: Modules do not match: sig type t = M.t val x : t val y : int end
     is not included in U
     Signatures containing unrepresentable items cannot be
     coerced to other module types.
     "x" is not representable.
     The layout of t is any
       because of the definition of t at line 2, characters 2-14.
     But the layout of t must be representable
       because it's the type of an item in a module being coerced.
|}]
[%%expect.type {|
|}]

module F (V : Value_witness) (M : S with type t = V.t) = struct
  type v = G(M).u
end
[%%expect.type {|
|}]

(* Coercing out of a module requires knowing the input's representation. *)
module Sig_from_unrepresentable (M : S) = struct
  module N : sig val y : int end = M
end
[%%expect.error {|
Line 2, characters 35-36:
2 |   module N : sig val y : int end = M
                                       ^
Error: Signature mismatch:
       Modules do not match:
         sig type t = M.t val x : t val y : int end
       is not included in
         sig val y : int end
       Signatures containing unrepresentable items cannot be
       coerced to other module types.
       "x" is not representable.
       The layout of t is any
         because of the definition of t at line 2, characters 2-14.
       But the layout of t must be representable
         because it's the type of an item in a module being coerced.
|}]
[%%expect.type {|
|}]

(* The same, in a submodule. *)
module Sig_from_unrepresentable_nested (M : S) = struct
  module O : sig module N : sig val y : int end end = struct module N = M end
end
[%%expect.error {|
Line 2, characters 54-77:
2 |   module O : sig module N : sig val y : int end end = struct module N = M end
                                                          ^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig module N : sig type t = M.t val x : t val y : int end end
       is not included in
         sig module N : sig val y : int end end
       In module "N":
       Modules do not match:
         sig type t = M.t val x : t val y : int end
       is not included in
         sig val y : int end
       In module "N":
       Signatures containing unrepresentable items cannot be
       coerced to other module types.
       "x" is not representable.
       The layout of t is any
         because of the definition of t at line 2, characters 2-14.
       But the layout of t must be representable
         because it's the type of an item in a module being coerced.
|}]
[%%expect.type {|
|}]

(* We can obtain sorts for things that don't have a runtime representation in
   the structure but do in the signature. *)
module Sig_primitive : sig type t : any val f : t end = struct
  type t = int -> int
  external f : int -> int = "%identity"
end
[%%expect.type {|
|}]

(* The constant and identity functors can take unrepresentable modules. *)
module F (M : S) = struct end
[%%expect.type {|
|}]

module F (M : S) = M
[%%expect.type {|
|}]

(* We're even able to take M's module type. *)
module F (M : S) = struct
  module type S1 = module type of M
end
[%%expect.type {|
|}]

(* Unpacking and repacking an unrepresentable module is allowed, since no
   conversion is needed. *)
let f (module M : S) = (module M : S)
[%%expect.type {|
|}]

module type S2 = sig
  type t : any
  val x : t
end

(* We need to know representations to unpack and repack at different types. *)
let f (module M : S) = (module M : S2)
[%%expect.error {|
Line 7, characters 31-32:
7 | let f (module M : S) = (module M : S2)
                                   ^
Error: Signature mismatch:
       Modules do not match:
         sig type t = M.t val x : t val y : int end
       is not included in
         S2
       Signatures containing unrepresentable items cannot be
       coerced to other module types.
       "x" is not representable.
       The layout of t is any
         because of the definition of t at line 2, characters 2-14.
       But the layout of t must be representable
         because it's the type of an item in a module being coerced.
|}]
[%%expect.type {|
|}]

let f (type a : value) (module M : S with type t = a) = (module M : S2)
[%%expect.type {|
|}]

(* Test [include functor]. *)
module type S = sig
  type t : any
  val x : t
end
[%%expect.type {|
|}]

module F(M : S) = struct
  let y = 42
end
[%%expect.type {|
|}]

module M1 = struct
  type t = int
  let x = 42
  include functor F
end
[%%expect.type {|
|}]

(* Same signature can be used at two different layouts *)
module M2 = struct
  type t = float#
  let x = #42.0
  include functor F
end
[%%expect.type {|
|}]

(* Generative functor *)
module F_gen(M : S)() = struct
  let y = 42
end

module M3 = struct
  type t = int
  let x = 42
  include functor F_gen
end
[%%expect.type {|
|}]

(* Includes in signatures have no runtime argument, so the items passed to the
   functor don't need to be representable. *)
module type F_type = functor (M : S) -> sig val y : int end
module type T = sig
  type t : any
  val x : t
  include functor F_type
end
[%%expect.type {|
|}]

(* Module aliases. A bare alias to a path inside an unrepresentable module is
   fine, because nothing is projected at runtime. *)
module type S2 = sig
  type t : any
  val x : t
  module N : Inner
end

module P : S2 = struct
  type t = int
  let x = 1
  module N = struct let y = 1 let z = 2 end
end

module A = P.N
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module type S2 = sig
2 |   type t : any
3 |   val x : t
4 |   module N : Inner
5 | end
Error: Illegal shadowing of included module type "S2/2" by "S2/1".
Lines 1-4, characters 0-3:
1 | module type S2 = sig
2 |   type t : any
3 |   val x : t
4 | end
  Module type "S2/2" came from this include.
Line 1, characters 4-5:
1 | let f (type a : value) (module M : S with type t = a) = (module M : S2)
        ^
  The value "f" has no valid type if "S2/2" is shadowed.
|}]
[%%expect.type {|
|}]

(* Constraining an alias makes the module exist at runtime, which requires
   projecting [N] out of [P]. *)
module A : Inner = P.N
[%%expect.type {|
|}]

module M : sig module A : Inner end = struct module A = P.N end
[%%expect.type {|
|}]

(* Like [any], abstract kinds are unrepresentable. *)

module type S = sig
  kind_ k
  type t : k
  val x : t
  val y : int
end
[%%expect.type {|
|}]

module F(M : S) = struct
  let f () = M.y
end
[%%expect.type {|
|}]

module F(M : S with kind_ k = value) = struct
  let f () = M.y
end
[%%expect.type {|
|}]

(* Interaction with GADTs *)

module type S = sig
  type t : any
  val x : t
end

type ('a : any) repr = Int : int repr
[%%expect.type {|
|}]

(* This test demonstrates a limitation of the current approach. [M]'s
   representation is computed lazily in the environment where [M] was bound, so
   it can't use GADT equations (here [a = int]) introduced later. *)

let read (type a : any) (repr : a repr) (module M : S with type t = a) : int =
  match repr with Int -> M.x
[%%expect.type {|
|}]

(* Typing of recursive modules is unique in that it
   constructs [Tcoerce_invalid] *)
module rec M : sig val f : int -> int end = struct
  external f : int -> int = "%identity"
end
[%%expect.type {|
|}]

(* Regression test: typing identifiers in signature contexts does not force
   addresses unnecessarily. *)

module M = struct
  let x = 42
end

module F(M : sig val x : int end) = M
[%%expect.type {|
|}]

module type S = sig
  open F (M)
  module type T = module type of struct let y = x end
end
[%%expect.type {|
|}]

(* Regression test: aliasable strengthening turns submodules into aliases,
   which does not require the enclosing module to be representable. A functor
   parameter is not aliasable, so the functor case needs a nested module. *)

module M : sig
  type t : any
  val x : t
  module O : sig end
end = struct
  type t = int
  let x = 0
  module O = struct end
end
[%%expect.type {|
|}]

(* Test printing an exception declared in a module with unrepresentable values.

   The toplevel can't identify the constructor for exceptions missing runtime
   addresses, so it falls back to an untyped printer. (We observe the same
   behavior when constructing exceptions through a functor application [F(A).E],
   for example.) *)

let saved = ref Exit

module M : sig
  type t : any
  val x : t
  exception E of bool
end = struct
  type t = int
  let x = 0
  exception E of bool
  let () = saved := E false
end

let _ = !saved;;
[%%expect.type {|
|}]

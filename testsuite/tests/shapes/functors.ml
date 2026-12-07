(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module type S = sig
  type t
  val x : t
end
[%%expect.type {|

module type S = sig type t val x : t end
|}]

module Falias (X : S) = X
[%%expect.type {|
module Falias : functor (X : S) -> sig type t = X.t val x : t end
|}]

module Finclude (X : S) = struct
  include X
end
[%%expect.type {|
module Finclude : functor (X : S) -> sig type t = X.t val x : t end
|}]

module Fredef (X : S) = struct
  type t = X.t
  let x = X.x
end
[%%expect.type {|
module Fredef : functor (X : S) -> sig type t = X.t val x : X.t end
|}]

module Fignore (_ : S) = struct
  type t = Fresh
  let x = Fresh
end
[%%expect.type {|
module Fignore : S -> sig type t = Fresh val x : t end
|}]

module Arg : S = struct
  type t = T
  let x = T
end
[%%expect.type {|
module Arg : S
|}]

include Falias(Arg)
[%%expect.type {|
type t = Arg.t
val x : t
|}]

include Finclude(Arg)
[%%expect.type {|
type t = Arg.t
val x : t
|}]

include Fredef(Arg)
[%%expect.type {|
type t = Arg.t
val x : Arg.t
|}]

include Fignore(Arg)
[%%expect.type {|
type t = Fignore(Arg).t = Fresh
val x : t
|}]

include Falias(struct type t = int let x = 0 end)
[%%expect.type {|
type t = int
val x : t
|}]

include Finclude(struct type t = int let x = 0 end)
[%%expect.type {|
type t = int
val x : t
|}]

include Fredef(struct type t = int let x = 0 end)
[%%expect.type {|
type t = int
val x : int
|}]

include Fignore(struct type t = int let x = 0 end)
[%%expect.type {|
type t = Fresh
val x : t
|}]

module Fgen () = struct
  type t = Fresher
  let x = Fresher
end
[%%expect.type {|
module Fgen : functor () -> sig type t = Fresher val x : t end
|}]

include Fgen ()
[%%expect.type {|
type t = Fresher
val x : t
|}]

(***************************************************************************)
(* Make sure we restrict shapes even when constraints imply [Tcoerce_none] *)
(***************************************************************************)

module type Small = sig
  type t
end
[%%expect.type {|
module type Small = sig type t end
|}]

module type Big = sig
  type t
  type u
end
[%%expect.type {|
module type Big = sig type t type u end
|}]

module type B2S = functor (X : Big) -> Small with type t = X.t
[%%expect.type {|
module type B2S = functor (X : Big) -> sig type t = X.t end
|}]

module Big_to_small1 : B2S = functor (X : Big) -> X
[%%expect.type {|
module Big_to_small1 : B2S
|}]

module Big_to_small2 : B2S = functor (X : Big) -> struct include X end
[%%expect.type {|
module Big_to_small2 : B2S
|}]

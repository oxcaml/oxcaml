(* TEST
 expect;
*)

(* An abstract module type may only be instantiated by a small module type:
   one that does not declare an abstract module type. *)

module type Small = sig type t module type B = sig type u end end
module type Large = sig module type A end
module type Large_via_definition = sig module type B = Large end
module type Large_via_functor_param = sig
  module F : functor (X : Large) -> sig end
end
module type Large_via_functor_result = sig
  module F : functor (X : sig end) -> Large
end
module type Large_via_generative_result = sig
  module F : functor () -> Large
end
[%%expect{|
module type Small = sig type t module type B = sig type u end end
module type Large = sig module type A end
module type Large_via_definition = sig module type B = Large end
module type Large_via_functor_param =
  sig module F : functor (X : Large) -> sig end end
module type Large_via_functor_result =
  sig module F : functor (X : sig end) -> Large end
module type Large_via_generative_result =
  sig module F : functor () -> Large end
|}]

(* Ascription *)
module Ascribe_small : sig module type T end = struct
  module type T = Small
end
[%%expect{|
module Ascribe_small : sig module type T end
|}]

module Ascribe_large : sig module type T end = struct
  module type T = Large
end
[%%expect{|
module Ascribe_large : sig module type T end
|}]

module Ascribe_large_via_definition : sig module type T end = struct
  module type T = Large_via_definition
end
[%%expect{|
module Ascribe_large_via_definition : sig module type T end
|}]

module Ascribe_large_via_functor_param : sig module type T end = struct
  module type T = Large_via_functor_param
end
[%%expect{|
module Ascribe_large_via_functor_param : sig module type T end
|}]

module Ascribe_large_via_functor_result : sig module type T end = struct
  module type T = Large_via_functor_result
end
[%%expect{|
module Ascribe_large_via_functor_result : sig module type T end
|}]

module Ascribe_large_via_generative_result : sig module type T end = struct
  module type T = Large_via_generative_result
end
[%%expect{|
module Ascribe_large_via_generative_result : sig module type T end
|}]

(* Functor application *)
module Apply (X : sig module type T end) = struct end
[%%expect{|
module Apply : functor (X : sig module type T end) -> sig end
|}]

module Apply_small = Apply (struct module type T = Small end)
[%%expect{|
module Apply_small : sig end
|}]

module Apply_large = Apply (struct module type T = Large end)
[%%expect{|
module Apply_large : sig end
|}]

(* Instantiation inside nested functor parameters, reached by signature
   inclusion after swapping sides twice. *)
module type Takes_small =
  functor (F : functor (X : sig module type T = Small end) -> sig end) ->
    sig end
module type Takes_large =
  functor (F : functor (X : sig module type T = Large end) -> sig end) ->
    sig end
[%%expect{|
module type Takes_small =
  functor (F : functor (X : sig module type T = Small end) -> sig end) ->
    sig end
module type Takes_large =
  functor (F : functor (X : sig module type T = Large end) -> sig end) ->
    sig end
|}]

module Check_small (G : Takes_small) =
  (G : functor (F : functor (X : sig module type T end) -> sig end) -> sig end)
[%%expect{|
module Check_small :
  functor (G : Takes_small)
    (F : functor (X : sig module type T end) -> sig end) -> sig end
|}]

module Check_large (G : Takes_large) =
  (G : functor (F : functor (X : sig module type T end) -> sig end) -> sig end)
[%%expect{|
module Check_large :
  functor (G : Takes_large)
    (F : functor (X : sig module type T end) -> sig end) -> sig end
|}]

(* Module type constraints on an abstract module type *)
module type With_small = sig module type T end with module type T = Small
[%%expect{|
module type With_small = sig module type T = Small end
|}]

module type With_large = sig module type T end with module type T = Large
[%%expect{|
module type With_large = sig module type T = Large end
|}]

module type Subst_small = sig
  module type T
  module M : T
end with module type T := Small
[%%expect{|
module type Subst_small = sig module M : Small end
|}]

module type Subst_large = sig
  module type T
  module M : T
end with module type T := Large
[%%expect{|
module type Subst_large = sig module M : Large end
|}]

(* A path to an abstract module type is small, since abstract module types
   range over small module types. *)
module Abstract_path (P : sig module type A end) = struct
  module M : sig module type T end = struct module type T = P.A end
end
[%%expect{|
module Abstract_path :
  functor (P : sig module type A end) ->
    sig module M : sig module type T end end
|}]

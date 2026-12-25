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
Lines 1-3, characters 47-3:
1 | ...............................................struct
2 |   module type T = Large
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig module type T = Large end
       is not included in
         sig module type T end
       Module type declarations do not match:
         module type T = Large
       does not match
         module type T
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
|}]

module Ascribe_large_via_definition : sig module type T end = struct
  module type T = Large_via_definition
end
[%%expect{|
Lines 1-3, characters 62-3:
1 | ..............................................................struct
2 |   module type T = Large_via_definition
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig module type T = Large_via_definition end
       is not included in
         sig module type T end
       Module type declarations do not match:
         module type T = Large_via_definition
       does not match
         module type T
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
|}]

module Ascribe_large_via_functor_param : sig module type T end = struct
  module type T = Large_via_functor_param
end
[%%expect{|
Lines 1-3, characters 65-3:
1 | .................................................................struct
2 |   module type T = Large_via_functor_param
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig module type T = Large_via_functor_param end
       is not included in
         sig module type T end
       Module type declarations do not match:
         module type T = Large_via_functor_param
       does not match
         module type T
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
|}]

module Ascribe_large_via_functor_result : sig module type T end = struct
  module type T = Large_via_functor_result
end
[%%expect{|
Lines 1-3, characters 66-3:
1 | ..................................................................struct
2 |   module type T = Large_via_functor_result
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig module type T = Large_via_functor_result end
       is not included in
         sig module type T end
       Module type declarations do not match:
         module type T = Large_via_functor_result
       does not match
         module type T
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
|}]

module Ascribe_large_via_generative_result : sig module type T end = struct
  module type T = Large_via_generative_result
end
[%%expect{|
Lines 1-3, characters 69-3:
1 | .....................................................................struct
2 |   module type T = Large_via_generative_result
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig module type T = Large_via_generative_result end
       is not included in
         sig module type T end
       Module type declarations do not match:
         module type T = Large_via_generative_result
       does not match
         module type T
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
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
Line 1, characters 21-61:
1 | module Apply_large = Apply (struct module type T = Large end)
                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Modules do not match: sig module type T = Large end is not included in
       sig module type T end
     Module type declarations do not match:
       module type T = Large
     does not match
       module type T
     An abstract module type can only be instantiated by a small module type,
     but this module type is large because it contains the abstract module
     type "A".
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
Line 2, characters 3-4:
2 |   (G : functor (F : functor (X : sig module type T end) -> sig end) -> sig end)
       ^
Error: Signature mismatch:
       Modules do not match:
         (F : $S1) -> ...
       is not included in
         (F : $T1) -> ...
       Module types do not match:
         $S1 = functor (X : sig module type T = Large end) -> sig end
       does not include
         $T1 = functor (X : sig module type T end) -> sig end
       Modules do not match:
         (X : $S1) -> ...
       is not included in
         (X : $T1) -> ...
       Module types do not match:
         $S1 = sig module type T end
       does not include
         $T1 = sig module type T = Large end
       Module type declarations do not match:
         module type T = Large
       does not match
         module type T
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
|}]

(* Module type constraints on an abstract module type *)
module type With_small = sig module type T end with module type T = Small
[%%expect{|
module type With_small = sig module type T = Small end
|}]

module type With_large = sig module type T end with module type T = Large
[%%expect{|
Line 1, characters 25-73:
1 | module type With_large = sig module type T end with module type T = Large
                             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this "with" constraint, the new definition of "T"
       does not match its original definition in the constrained signature:
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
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
Lines 1-4, characters 26-31:
1 | ..........................sig
2 |   module type T
3 |   module M : T
4 | end with module type T := Large
Error: In this "with" constraint, the new definition of "T"
       does not match its original definition in the constrained signature:
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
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

(* TEST
 expect;
*)

(* Pure functors ([@pure]), without -pure-functor-args *)

module type S = sig type t end
module Int = struct type t = int end
[%%expect{|
module type S = sig type t end
module Int : sig type t = int end
|}]

(* Inference: bodies of syntactic pure values are pure *)
module Inferred (X : S) = struct
  type t = X.t list
  let x = []
  let f y = y :: x
  module M = struct let y = x end
end
[%%expect{|
module Inferred :
  functor [@pure] (X : S) ->
    sig
      type t = X.t list
      val x : ('a : any). 'a list
      val f : 'a -> 'a list
      module M : sig val y : ('a : any). 'a list end
    end
|}]

(* Curried functors: all the arrows of the chain *)
module Curried (X : S) (Y : S) = struct type t = X.t * Y.t end
[%%expect{|
module Curried :
  functor [@pure] (X : S) (Y : S) -> sig type t = X.t * Y.t end
|}]

(* Applications of pure functors are pure *)
module Applies_pure (X : S) = struct
  module M = Inferred (X)
  type t = M.t
end
[%%expect{|
module Applies_pure :
  functor [@pure] (X : S) ->
    sig
      module M :
        sig
          type t = X.t list
          val x : ('a : any). 'a list
          val f : 'a -> 'a list
          module M : sig val y : ('a : any). 'a list end
        end
      type t = M.t
    end
|}]

(* Not inferred *)
module Has_ref (X : S) = struct type t = X.t let r = ref 0 end
module Has_effect (X : S) = struct type t = X.t let () = print_endline "x" end
module Has_eval (X : S) = struct type t = X.t;; print_endline "x" end
module Has_seq (X : S) = struct let x = (print_endline "x"; 3) end
module Applies_impure (X : S) = struct module M = Has_ref (X) end
module Has_exn (X : S) = struct exception E end
module Stateless (X : sig val f : int -> int @@ stateless end) = struct
  let y = X.f 3
end
[%%expect{|
module Has_ref : functor (X : S) -> sig type t = X.t val r : int ref end
module Has_effect : functor (X : S) -> sig type t = X.t end
module Has_eval : functor (X : S) -> sig type t = X.t end
module Has_seq : functor (X : S) -> sig val x : int end
module Applies_impure :
  functor (X : S) -> sig module M : sig type t = X.t val r : int ref end end
module Has_exn : functor (X : S) -> sig exception E end
module Stateless :
  functor (X : sig val f : int -> int @@ stateless end) ->
    sig val y : int end
|}]

(* Syntax: the marker on definitions *)
module D1 (X : S) = struct type t = X.t end [@@pure]
module D2 = functor [@pure] (X : S) -> struct type t = X.t end
module D3 = functor (X : S) -> struct type t = X.t end [@@pure]
module D4 (X : S) : sig type t end = struct type t = X.t end [@@pure]
module D5 : functor (X : S) -> sig type t end =
  functor (X : S) -> struct type t = X.t end
[@@pure]
module D6 (X : S) (Y : S) = struct type t = X.t * Y.t end [@@pure]
[%%expect{|
module D1 : functor [@pure] (X : S) -> sig type t = X.t end
module D2 : functor [@pure] (X : S) -> sig type t = X.t end
module D3 : functor [@pure] (X : S) -> sig type t = X.t end
module D4 : functor [@pure] (X : S) -> sig type t end
module D5 : functor [@pure] (X : S) -> sig type t end
module D6 : functor [@pure] (X : S) (Y : S) -> sig type t = X.t * Y.t end
|}]

(* Syntax: the marker on declarations and module types *)
module type Sigs = sig
  module F1 : functor (X : S) -> sig type t end [@@pure]
  module F2 (X : S) : sig type t end [@@pure]
  module F3 : functor [@pure] (X : S) -> sig type t end
  module F4 : (S -> S) [@pure]
  module F5 (X : S) (Y : S) : S [@@pure]
  module F6 : functor (X : S) -> sig type t end
end
module type T1 = functor [@pure] (X : S) -> S
module type T2 = functor (X : S) -> S [@@pure]
module type T3 = (functor (X : S) -> S) [@pure]
[%%expect{|
module type Sigs =
  sig
    module F1 : functor [@pure] (X : S) -> sig type t end
    module F2 : functor [@pure] (X : S) -> sig type t end
    module F3 : functor [@pure] (X : S) -> sig type t end
    module F4 : functor [@pure] (_ : S) -> S
    module F5 : functor [@pure] (X : S) (Y : S) -> S
    module F6 : functor (X : S) -> sig type t end
  end
module type T1 = functor [@pure] (X : S) -> S
module type T2 = functor [@pure] (X : S) -> S
module type T3 = functor [@pure] (X : S) -> S
|}]

(* The marker on a functor parameter's type *)
module Higher (G : functor [@pure] (X : S) -> S) = struct
  module M = G (Int)
end
[%%expect{|
module Higher :
  functor [@pure] (G : functor [@pure] (X : S) -> S) ->
    sig module M : sig type t = G(Int).t end end
|}]

(* Annotated functors that need the stateless check *)
module Stateless_marked (X : sig val f : int -> int @@ stateless end) = struct
  let y = X.f 3
end [@@pure]
[%%expect{|
module Stateless_marked :
  functor [@pure] (X : sig val f : int -> int @@ stateless end) ->
    sig val y : int @@ immutable uncontended end
|}]

(* Annotated functors are checked *)
module Bad1 (X : S) = struct let r = ref 0 end [@@pure]
[%%expect{|
Line 1, characters 37-42:
1 | module Bad1 (X : S) = struct let r = ref 0 end [@@pure]
                                         ^^^^^
Error: This expression is neither a pure value nor stateless.
       The body of a pure functor (marked "[@pure]") must not have side effects.
|}]

module Bad2 (X : S) = struct let () = print_endline "x" end [@@pure]
[%%expect{|
Line 1, characters 38-55:
1 | module Bad2 (X : S) = struct let () = print_endline "x" end [@@pure]
                                          ^^^^^^^^^^^^^^^^^
Error: This binding binds no variables, and its expression is not a pure value.
       The body of a pure functor (marked "[@pure]") must not have side effects.
|}]

module Bad3 (X : S) = struct let _ = print_endline "x" end [@@pure]
[%%expect{|
Line 1, characters 37-54:
1 | module Bad3 (X : S) = struct let _ = print_endline "x" end [@@pure]
                                         ^^^^^^^^^^^^^^^^^
Error: This binding binds no variables, and its expression is not a pure value.
       The body of a pure functor (marked "[@pure]") must not have side effects.
|}]

module Bad4 (X : S) = struct print_endline "x";; end [@@pure]
[%%expect{|
Line 1, characters 29-46:
1 | module Bad4 (X : S) = struct print_endline "x";; end [@@pure]
                                 ^^^^^^^^^^^^^^^^^
Error: This expression is not a pure value.
       The body of a pure functor (marked "[@pure]") must not have side effects.
|}]

module Bad5 (X : S) = struct module M = Has_ref (X) end [@@pure]
[%%expect{|
Line 1, characters 40-51:
1 | module Bad5 (X : S) = struct module M = Has_ref (X) end [@@pure]
                                            ^^^^^^^^^^^
Error: This applies the functor Has_ref, which is not pure.
       The body of a pure functor (marked "[@pure]") must not have side effects.
|}]

module Bad6 (X : S) = struct exception E end [@@pure]
[%%expect{|
Line 1, characters 29-40:
1 | module Bad6 (X : S) = struct exception E end [@@pure]
                                 ^^^^^^^^^^^
Error: This defines a fresh extension constructor.
       The body of a pure functor (marked "[@pure]") must not have side effects.
|}]

module Bad7 (X : S) = struct let x = (print_endline "x"; 3) end [@@pure]
[%%expect{|
Line 1, characters 37-59:
1 | module Bad7 (X : S) = struct let x = (print_endline "x"; 3) end [@@pure]
                                         ^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is neither a pure value nor stateless.
       The body of a pure functor (marked "[@pure]") must not have side effects.
|}]

module Bad8 (X : S) = struct
  let x = let module M = Has_ref (X) in 3
end [@@pure]
[%%expect{|
Line 2, characters 10-41:
2 |   let x = let module M = Has_ref (X) in 3
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is neither a pure value nor stateless.
       The body of a pure functor (marked "[@pure]") must not have side effects.
|}]

(* Inner functors are not part of the body *)
module Ok_inner (X : S) = struct
  module Inner (Y : S) = struct let r = ref 0 end
end [@@pure]
[%%expect{|
module Ok_inner :
  functor [@pure] (X : S) ->
    sig module Inner : functor (Y : S) -> sig val r : int ref end end
|}]

(* Subtyping: a pure functor can be used as an impure one *)
module Sub1 : functor (X : S) -> sig type t end = D1
[%%expect{|
module Sub1 : functor (X : S) -> sig type t end
|}]

(* but not conversely *)
module Sub2 : functor [@pure] (X : S) -> sig type t end = Has_ref
[%%expect{|
Line 1, characters 58-65:
1 | module Sub2 : functor [@pure] (X : S) -> sig type t end = Has_ref
                                                              ^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         functor (X : S) -> sig type t = X.t val r : int ref end
       is not included in
         functor [@pure] (X : S) -> sig type t end
       The first functor is not pure, but the second is
       (it is marked "[@pure]").
|}]

module Sub3 : sig module F (X : S) : S [@@pure] end = struct
  module F (X : S) = struct type t = X.t let r = ref 0 end
end
[%%expect{|
Lines 1-3, characters 54-3:
1 | ......................................................struct
2 |   module F (X : S) = struct type t = X.t let r = ref 0 end
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           module F : functor (X : S) -> sig type t = X.t val r : int ref end
         end
       is not included in
         sig module F : functor [@pure] (X : S) -> S end
       In module "F":
       Modules do not match:
         functor (X : S) -> sig type t = X.t val r : int ref end
       is not included in
         functor [@pure] (X : S) -> S
       In module "F":
       The first functor is not pure, but the second is
       (it is marked "[@pure]").
|}]

(* Higher-order: parameters are contravariant *)
module type Takes_pure = functor (G : functor [@pure] (X : S) -> S) -> S
module type Takes_impure = functor (G : functor (X : S) -> S) -> S
module Check1 (M : Takes_impure) : Takes_pure = M
[%%expect{|
module type Takes_pure = functor (G : functor [@pure] (X : S) -> S) -> S
module type Takes_impure = functor (G : functor (X : S) -> S) -> S
module Check1 : functor (M : Takes_impure) -> Takes_pure
|}]

module Check2 (M : Takes_pure) : Takes_impure = M
[%%expect{|
Line 1, characters 48-49:
1 | module Check2 (M : Takes_pure) : Takes_impure = M
                                                    ^
Error: Signature mismatch:
       Modules do not match:
         (G : $S1) -> ...
       is not included in
         (G : $T1) -> ...
       Module types do not match:
         $S1 = functor [@pure] (X : S) -> S
       does not include
         $T1 = functor (X : S) -> S
       The first functor is not pure, but the second is
       (it is marked "[@pure]").
|}]

(* Printing round-trip: the printed signatures can be used as signatures *)
module Round_trip : sig
  module Inferred :
    functor [@pure] (X : S) ->
      sig
        type t = X.t list
        val x : 'a list
        val f : X.t -> X.t list
        module M : sig val y : 'a list end
      end
  module Curried :
    functor [@pure] (X : S) (Y : S) -> sig type t = X.t * Y.t end
  module Higher :
    functor (G : functor [@pure] (X : S) -> S) -> sig module M : sig type t = G(Int).t end end
end = struct
  module Inferred = Inferred
  module Curried = Curried
  module Higher = Higher
end
[%%expect{|
module Round_trip :
  sig
    module Inferred :
      functor [@pure] (X : S) ->
        sig
          type t = X.t list
          val x : 'a list
          val f : X.t -> X.t list
          module M : sig val y : 'a list end
        end
    module Curried :
      functor [@pure] (X : S) (Y : S) -> sig type t = X.t * Y.t end
    module Higher :
      functor (G : functor [@pure] (X : S) -> S) ->
        sig module M : sig type t = G(Int).t end end
  end
|}]

(* Mixed chains *)
module Mixed1 (X : S) = functor [@pure] (Y : S) -> struct type t = Y.t end
module Mixed2 (X : S) () = struct type t = X.t end [@@pure]
[%%expect{|
module Mixed1 : functor [@pure] (X : S) (Y : S) -> sig type t = Y.t end
module Mixed2 : functor [@pure] (X : S) () -> sig type t = X.t end
|}]

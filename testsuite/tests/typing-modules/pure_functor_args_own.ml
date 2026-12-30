(* TEST
 flags = "-pure-functor-args";
 expect;
*)

(* The result type of an impure functor loses the paths that apply functors
   to its own modules ([G(N)] for its submodule [N]): otherwise [F(A).u]
   could expand to [G(F(A).N).t], with the impure [F(A)] in a functor
   argument. The body is typed as usual. *)

module type S = sig type t end
module B = struct type t = int end
module G (X : S) = struct type t end [@@pure]
module GL (X : S) = struct type t = X.t list end [@@pure]
module Cmp (X : S) = struct type witness end [@@pure]
[%%expect{|
module type S = sig type t end
module B : sig type t = int end
module G : functor [@pure] (X : S) -> sig type t end
module GL : functor [@pure] (X : S) -> sig type t = X.t list end
module Cmp : functor [@pure] (X : S) -> sig type witness end
|}]

(* Inside the body, applications to local modules keep their paths *)
module H1 (X : S) = struct
  module T = struct type t = X.t let r = ref 0 end
  module C = Cmp (T)
  let same (x : C.witness) : C.witness = x
  type u = G(T).t
  type v = GL(T).t
  type w = T.t
end
[%%expect{|
module H1 :
  functor (X : S) ->
    sig
      module T : sig type t = X.t val r : int ref end
      module C : sig type witness end
      val same : C.witness -> C.witness
      type u
      type v = T.t list
      type w = T.t
    end
|}]

(* A value whose type mentions such an application can't be cleaned *)
module H1' (X : S) = struct
  module T = struct type t = X.t let r = ref 0 end
  module C = Cmp (T)
  let same (x : C.witness) : Cmp(T).witness = x
end
[%%expect{|
Lines 1-5, characters 11-3:
1 | ...........(X : S) = struct
2 |   module T = struct type t = X.t let r = ref 0 end
3 |   module C = Cmp (T)
4 |   let same (x : C.witness) : Cmp(T).witness = x
5 | end
Error: This functor is not pure, and its result mentions "Cmp(T)", which
       applies a functor to one of the result's own modules, in a way that
       cannot be removed from its type
       (because -pure-functor-args is enabled). Applying this functor in a
       path would make it appear in the functor argument of that application.
|}]

(* Outside, [u] is abstract, [v] is expanded and [w] is unchanged *)
type t1 = H1(B).u
let f (x : t1) : int = x
[%%expect{|
type t1 = H1(B).u
Line 2, characters 23-24:
2 | let f (x : t1) : int = x
                           ^
Error: The value "x" has type "t1" = "H1(B).u"
       but an expression was expected of type "int"
|}]

let f (x : H1(B).v) : int list = x
let g (x : H1(B).w) : int = x
[%%expect{|
val f : H1(B).v -> int list = <fun>
val g : H1(B).w -> int = <fun>
|}]

(* Bindings of the application lose the equations too *)
module M = H1 (B)
let f (x : M.u) : G(M.T).t = x
[%%expect{|
module M :
  sig
    module T : sig type t = B.t val r : int ref end
    module C : sig type witness = H1(B).C.witness end
    val same : C.witness -> C.witness
    type u = H1(B).u
    type v = T.t list
    type w = T.t
  end
Line 2, characters 29-30:
2 | let f (x : M.u) : G(M.T).t = x
                                 ^
Error: The value "x" has type "M.u" = "H1(B).u"
       but an expression was expected of type "G(M.T).t"
|}]

(* The Comparable.Make(T) pattern: including an application to a local
   module works, and the included types become abstract outside *)
module Make (X : S) = struct
  type witness
  let compare (_ : X.t) (_ : X.t) = 0
end [@@pure]
module H10 (X : S) = struct
  module T = struct
    module Key = struct type t = X.t end
    type t = Key.t
    let r = ref 0
    include Make (Key)
  end
  include Make (T)
  let w : witness option = None
  let tw : T.witness option = None
end
module M10 = H10 (B)
let f (x : M10.witness option) = x = M10.w
[%%expect{|
module Make :
  functor [@pure] (X : S) ->
    sig type witness val compare : X.t -> X.t -> int end
module H10 :
  functor (X : S) ->
    sig
      module T :
        sig
          module Key : sig type t = X.t end
          type t = Key.t
          val r : int ref
          type witness
          val compare : Key.t -> Key.t -> int
        end
      type witness
      val compare : T.t -> T.t -> int
      val w : witness option
      val tw : T.witness option
    end
module M10 :
  sig
    module T :
      sig
        module Key : sig type t = B.t end
        type t = Key.t
        val r : int ref
        type witness = H10(B).T.witness
        val compare : Key.t -> Key.t -> int
      end
    type witness = H10(B).witness
    val compare : T.t -> T.t -> int
    val w : witness option
    val tw : T.witness option
  end
val f : M10.witness option -> bool = <fun>
|}]

(* Submodules and inner functors *)
module H2 (X : S) = struct
  let r = ref 0
  module N = struct module M = struct type t = X.t end end
  type u = G(N.M).t
  module K (Y : S) = struct
    module P = struct type t = Y.t end
    type v = G(P).t
  end
end
[%%expect{|
module H2 :
  functor (X : S) ->
    sig
      val r : int ref
      module N : sig module M : sig type t = X.t end end
      type u
      module K :
        functor [@pure] (Y : S) ->
          sig module P : sig type t = Y.t end type v end
    end
|}]

(* [include], [open] and first-class modules *)
module H3 (X : S) = struct
  let r = ref 0
  include struct module N = struct type t = X.t end end
  type u = G(N).t
  open struct module O = struct type t = X.t end end
  type v = G(O).t
  let m = (module N : S)
end
[%%expect{|
module H3 :
  functor (X : S) ->
    sig
      val r : int ref
      module N : sig type t = X.t end
      type u
      type v
      val m : (module S)
    end
|}]

(* Named module types are expanded where needed *)
module type R = sig module N : S type u = G(N).t end
module H4 (X : S) : R = struct
  module N = struct type t = X.t let r = ref 0 end
  type u = G(N).t
end
[%%expect{|
module type R = sig module N : S type u = G(N).t end
module H4 : functor (X : S) -> sig module N : S type u end
|}]

(* Where the paths can't be removed, it's an error *)
module H5 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  module type MT = sig val x : G(N).t end
end
[%%expect{|
Lines 1-4, characters 10-3:
1 | ..........(X : S) = struct
2 |   module N = struct type t = X.t let r = ref 0 end
3 |   module type MT = sig val x : G(N).t end
4 | end
Error: This functor is not pure, and its result mentions "G(N)", which applies
       a functor to one of the result's own modules, in a way that cannot be
       removed from its type (because -pure-functor-args is enabled).
       Applying this functor in a path would make it appear in the functor
       argument of that application.
|}]

module H6 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  module K (Y : sig type u = G(N).t end) = struct end
end
[%%expect{|
Lines 1-4, characters 10-3:
1 | ..........(X : S) = struct
2 |   module N = struct type t = X.t let r = ref 0 end
3 |   module K (Y : sig type u = G(N).t end) = struct end
4 | end
Error: This functor is not pure, and its result mentions "G(N)", which applies
       a functor to one of the result's own modules, in a way that cannot be
       removed from its type (because -pure-functor-args is enabled).
       Applying this functor in a path would make it appear in the functor
       argument of that application.
|}]

(* Module types defined in the result, and functor parameters, have their own
   modules: those are fine *)
module H7 (X : S) = struct
  let r = ref 0
  module type MT = sig module N : S type u = G(N).t end
  module K (Y : sig module N : S type u = G(N).t end) = struct end
end
[%%expect{|
module H7 :
  functor (X : S) ->
    sig
      val r : int ref
      module type MT = sig module N : S type u = G(N).t end
      module K :
        functor [@pure] (Y : sig module N : S type u = G(N).t end) -> sig end
    end
|}]

(* Functor types in signatures are cleaned in the same way, so that
   implementations and interfaces agree *)
module type FT = functor (X : S) -> sig module N : S type u = G(N).t end
[%%expect{|
module type FT = functor (X : S) -> sig module N : S type u end
|}]

module H8 : functor (X : S) -> sig module T : S type u = G(T).t end = H1
[%%expect{|
module H8 : functor (X : S) -> sig module T : S type u end
|}]

module type FT' =
  functor (X : S) -> sig module N : S module type MT = sig val x : G(N).t end end
[%%expect{|
Line 2, characters 10-81:
2 |   functor (X : S) -> sig module N : S module type MT = sig val x : G(N).t end end
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This functor is not pure, and its result mentions "G(N)", which applies
       a functor to one of the result's own modules, in a way that cannot be
       removed from its type (because -pure-functor-args is enabled).
       Applying this functor in a path would make it appear in the functor
       argument of that application.
|}]

(* Pure functors and applications to the parameter are unchanged *)
module P (X : S) = struct
  module N = struct type t = X.t end
  type u = G(N).t
end
module type PT = functor [@pure] (X : S) -> sig module N : S type u = G(N).t end
module H9 (X : S) = struct
  let r = ref 0
  type u = G(X).t
end
[%%expect{|
module P :
  functor [@pure] (X : S) ->
    sig module N : sig type t = X.t end type u = G(N).t end
module type PT =
  functor [@pure] (X : S) -> sig module N : S type u = G(N).t end
module H9 : functor (X : S) -> sig val r : int ref type u = G(X).t end
|}]
